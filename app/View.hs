-- | The page around the canvas: the HUD, the menu with its settings, and the touch buttons.
module View (Put, Msg (..), coverOf, viewPage, showLive, previewId) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Miso (DOMRef, View, text)
import Miso qualified
import Miso.CSS qualified as CSS
import Miso.Html hiding (label_)
import Miso.Html qualified as Html
import Miso.Html.Property
import Miso.Property (textProp)
import Miso.Svg.Element (path_, polyline_)
import Miso.Svg.Property (d_, fill_, points_, strokeWidth_, stroke_, viewBox_)
import Mparkour.Bindings
import Mparkour.FrameStats
import Mparkour.Ghosts (Body (..), Ghost (..), Log (..), Origin (..), Run (..), Start (..))
import Mparkour.Level
import Mparkour.Model
import Mparkour.Options
import Mparkour.Procedural (Making (..), Recipe (..), defaultRecipe, endless, marginsOf, techName)
import Mparkour.Scheme
import Mparkour.Sim
import Mparkour.Ways (Route (..), describe)
import Relude.Extra.Foldable1 (maximum1, minimum1)
import Render (Scene3D, previewSize)
import Storage hiding (Settings (..))
import Web

-- | Puts a part in the page: its name, what it shows of the game, and how. Miso only builds a
-- part again when what it shows changes: building all of the page takes longer than a frame.
type Put c = forall a m. (Eq a) => MisoString -> (Model -> a) -> (a -> View c () a Msg) -> View c () m Msg

data Msg
  = -- | A part of the page is there.
    Mounted
  | -- | Shows the game as it is now in a part of the page.
    Refresh
  | -- | A new frame: its time, the input since the last one, the look now (yaw and pitch), and what is made of a
    -- procedural map.
    Frame Double [Raw] (Double, Double) [Making]
  | -- | Draws the frame of this time.
    Draw Double
  | -- | That is done, and took so many ms.
    Drawn Double Double
  | -- | Brings the page and the browser up to date with the game.
    Tell
  | -- | A new element for a canvas, for this colorscheme.
    NewCanvas Scheme DOMRef
  | NewScene Scene3D
  | -- | Starts or resumes playing, after a change.
    Play (Model -> Model)
  | Change (Model -> Model)
  | -- | News from the room.
    Heard (Model -> Model)
  | -- | A new room, or none.
    EnterRoom Bool
  | CopyLink MisoString
  | -- | A change at a time, after the input until then.
    Changed Double [Raw] (Model -> Model)

open :: Page -> Msg
open page = Change (\m -> m{page})

setOption :: (Options -> Options) -> Msg
setOption f = Change (\m -> m{options = f m.options})

-- | What lies over the game while it isn't played.
data Cover
  = -- | The menu, open at a page, without what is open on it.
    Menu Page
  | -- | How many checkpoints there are of a map in the making, and how full the bar is, up to 1.
    Loading MisoString Double
  | -- | A click anywhere starts the map.
    Invitation
  deriving stock (Eq)

coverOf :: Model -> Maybe Cover
coverOf m
  | m.playing = Nothing
  | Just now <- m.making = Just (Loading (ms (length now.made + 1) <> (if endless now.plan then "" else " / " <> ms (now.plan.sections + 1))) m.loaded)
  | otherwise = case m.page of
      Starting -> Nothing
      Invited -> Just Invitation
      Maps _ -> Just (Menu (Maps Nothing))
      Rebinding _ -> Just (Menu Controls)
      ConfirmReset page -> Just (Menu page)
      page -> Just (Menu page)

-- | Everything. All covers are in one element, so that the background stays when one follows another. The menu's pages
-- stay, hidden, so that opening one is fast. This many of them are filled, and the one that shows. With a map picked,
-- there is a run to resume.
viewPage :: Put c -> (Maybe Cover, Bool, Int) -> View c () m Msg
viewPage pane (cover, hasRun, made) =
  box
    "game"
    [ div_ [class_ ("menu" <> if cover == Just Invitation then " inviting" else if hasRun then "" else " rainy"), hidden_ (isNothing cover)] $
        navigation pane shown hasRun
          : [div_ [class_ "page", hidden_ (not shows)] [content | i <= made || shows] | (i, (page, content)) <- zip [1 :: Int ..] pages, let shows = shown == Just page]
          ++ [box "loading" [line ("Making the map: " <> checkpoints <> " checkpoints"), loadingBar done, button "" cancel "Cancel"] | Just (Loading checkpoints done) <- [cover]]
          ++ [button "invitation" (Play id) "Click to play" | cover == Just Invitation]
    , -- With a key, so that another scheme gets a new canvas with a new scene.
      pane "canvas" (schemeOf . (.options)) (\scheme -> div_ [] [div_ [id_ "view", Miso.key_ (show @MisoString scheme), Miso.onCreatedWith (NewCanvas scheme)] []])
    , pane "hud" hudOf hud
    ]
  where
    shown = listToMaybe [page | Just (Menu page) <- [cover]]
    cancel = Change (\m -> m{making = Nothing})
    loadingBar done = div_ [class_ "bar"] [div_ [CSS.style_ [CSS.transform ("scaleX(" <> show done <> ")")]] []]
    pages =
      [ (Maps Nothing, mapSelection pane)
      , (Procedural, procedural pane)
      , (Multiplayer, multiplayer pane)
      , (Settings, settings pane)
      , (Controls, controls pane)
      ]

-- | The menu's buttons, beside each of its pages.
navigation :: Put c -> Maybe Page -> Bool -> View c () m Msg
navigation pane shown hasRun =
  div_ [class_ "nav", hidden_ (isNothing shown)] $
    (if hasRun then [button "" (Play id) "Resume", to (Maps Nothing) "Maps"] else [to (Maps Nothing) "Play"])
      ++ [to Procedural "Procedural", to Multiplayer "Multiplayer", to Controls "Controls", to Settings "Settings"]
      ++ [pane "problems" problems (div_ [] . map (box "problem" . pure . text))]
  where
    to page = button (if shown == Just page then "picked" else "") (open page)

-- | What the menu warns of.
problems :: Model -> [MisoString]
problems m = map ms (maybeToList m.problem) ++ ["Your browser blocks storage for this page, so your settings and runs won't be saved." | not m.canSave]

-- | Shows what changes in almost every frame, without miso: 'hud' leaves these empty.
showLive :: Model -> IO ()
showLive m = showNumbers (ms (clock (runSeconds p))) (round m.fps.average) (isJust p.ga) (p.cooldown > 0) (round (100 * clamp01 gaFill))
  where
    -- The GA meter: charge while flying, else the cooldown. Empty with no GA left.
    p = m.me.now
    gaFill = maybe (if hasUse p then 1 - p.cooldown / gaCooldown else 0) (chargeOf . (.gaTime)) p.ga

-- | A button of a class, with what a click does and its label.
button :: MisoString -> Msg -> MisoString -> View c () m Msg
button class' msg label = button_ [class_ class', onClick msg] [text label]

box :: MisoString -> [View c () m Msg] -> View c () m Msg
box class' = div_ [class_ class']

line :: MisoString -> View c () m Msg
line content = div_ [] [text content]

-- | Only for touch screens. "Input" reads the commands from the ids.
touchButtons :: View c () m Msg
touchButtons = box "touch" (button_ [id_ "pause", onClick (open Settings)] [text "☰"] : touched "joystick" "Move" : [touched (show c) label | (c, label) <- buttons])
  where
    touched name label = button_ [id_ name] [text label]
    buttons = [(BackToCheckpoint, "Reset"), (Act Beam, "Beam"), (Act Crouch, "Crouch"), (Act GA, "GA"), (Act Jump, "Jump")]

-- | What the HUD shows, but for what 'showLive' does. Most of it only while playing: in the
-- menu the HUD would hold up the answer to a click.
data Hud = Hud
  { gaReady :: Bool
  , score :: ((MisoString, MisoString), MisoString)
  -- ^ What is above the time, with its class, and what is below it.
  , notices :: [(MisoString, MisoString)]
  -- ^ Boxes, each with its class.
  , ways :: Maybe ([(MisoString, Bool)], [MisoString])
  -- ^ The ways to the next checkpoint, with the one the player looks at, and more about them.
  , wrong :: Maybe Text
  -- ^ What was the most off in the last try at one.
  , friends :: [MisoString]
  -- ^ The others in the room, and where they are.
  , timing :: Maybe FrameStats
  , touch :: Bool
  }
  deriving stock (Eq)

hudOf :: Model -> Hud
hudOf m =
  Hud
    { gaReady = canGa m.course.level p
    , score
    , notices
    , ways = waysOf m.options.bindings <$> (guard m.playing >> m.guide)
    , wrong = guard m.playing >> m.run.wrong
    , friends = [name <> ": " <> place | (name, place, _) <- friendsOf m]
    , timing = m.frames <$ guard (m.playing && m.options.showFrames)
    , touch = m.playing && m.phone
    }
  where
    p = m.me.now
    score
      | isEndless m = (("score", ms p.checkpoint), "Best " <> ms m.bestScore)
      | otherwise = (("", "Checkpoint " <> ms (p.checkpoint + 1) <> skippedFrom <> " / " <> ms (length m.course.level.checkpoints)), "Deaths " <> ms p.deaths)
    skippedFrom = maybe "" (\(checkpoint, _) -> " (" <> ms (checkpoint + 1) <> ")") p.skippedFrom
    notices =
      [("gaunlimited", "∞") | p.gaLeft == Unlimited]
        ++ [("orbnotice", missingOrbs n) | Just n <- [p.orbNotice]]
        ++ [("problem", ms e) | Just e <- [m.problem]]
        ++ [("hint", hint) | m.playing, hint /= ""]
    missingOrbs n = "Pick up the " <> (if n.orbsNeed == 1 then "orb" else "orbs") <> ". " <> ms n.orbsHave <> "/" <> ms n.orbsNeed
    hint
      | isJust p.finishedAt = finished <> freeMode
      | isEndless m, p.checkpoint > 0 = ""
      | isEndless m = maybe "" (\n -> "You reached " <> ms (checkpointCount n) <> ". ") m.lastScore <> "How far can you get? One reset ends the run."
      | otherwise = maybe "" (ms . unwords . map keyOr . words . (.cpHint)) (m.course.level.checkpoints !? p.checkpoint)
    finished
      | isJust p.skippedFrom = "Finished, but with skipped checkpoints. "
      | otherwise = "Finished in " <> ms (clock (runSeconds p)) <> ". "
    freeMode = "Free mode: the ground is safe and GA is unlimited. " <> keysFor RestartRun m.options.bindings <> " to run again"
    -- The maps' hints call these keys by what they are at first.
    keyOr = \case
      "Shift" -> shortNames (Act GA) m.options.bindings
      "Space" -> shortNames (Act Jump) m.options.bindings
      word -> word

waysOf :: Bindings -> Guide -> ([(MisoString, Bool)], [MisoString])
waysOf bindings g = case pickedWay g of
  Just (i, _) ->
    ( [(ms (decimals 2 r.seconds <> " s  " <> describe r.way), i == k) | (k, r) <- zip [0 ..] found]
    , [mconcat [keysFor NextWay bindings <> " for another way, " | length found > 1] <> keysFor ShowWays bindings <> " to hide"]
    )
  Nothing -> ([], [if null (drop 1 g.ways) then "Found no way with one GA." else "Looking for ways..."])
  where
    found = concat (take 1 g.ways)

hud :: Hud -> View c () m Msg
hud h =
  box "hud" $
    [ box ("crosshair" <> if h.gaReady then " ready" else "") []
    , box "status" ([notice above, div_ [id_ "time"] [], line below, div_ [id_ "fps"] []] ++ map line h.friends ++ [frameTiming f | Just f <- [h.timing]])
    , div_ [id_ "gameter"] [div_ [id_ "gafill"] []]
    ]
      ++ map notice h.notices
      ++ [box "ways" (map wayLine ways ++ maybe [] lastTry h.wrong ++ map (box "more" . pure . text) more) | Just (ways, more) <- [h.ways]]
      ++ [touchButtons | h.touch]
  where
    lastTry wrong = [box "wrong" [text ("Last try: " <> ms wrong)]]
    wayLine (way, chosen) = div_ [class_ (if chosen then "picked" else "")] [text way]
    notice (class', content) = box class' [text content]
    (above, below) = h.score

checkpointCount :: Int -> Text
checkpointCount n = show n <> (if n == 1 then " checkpoint" else " checkpoints")

-- | A command's keys, for text.
keysFor :: Command -> Bindings -> MisoString
keysFor c = ms . shortNames c

clock :: Double -> Text
clock s = show minutes <> ":" <> twoDigits seconds <> "." <> twoDigits hundredths
  where
    -- In whole numbers: printf and divMod' of a Double are slow, and this runs every frame.
    (wholeSeconds, hundredths) = (round (100 * s) :: Int) `quotRem` 100
    (minutes, seconds) = wholeSeconds `quotRem` 60
    twoDigits = T.justifyRight 2 '0' . show

-- | The infinite mode, and maps made of random sections as the player wants them.
procedural :: Put c -> View c () m Msg
procedural pane =
  div_
    []
    [ pane "infinite" (\m -> (m.bestScore, startMade m)) $ \(best, canStart) ->
        let start = (if canStart then Play else Change) (startInfinite . (\m -> m{lastScore = Nothing}))
            about = "An easy course of slingshots that never ends. One reset ends the run."
         in div_ [] [row "Infinite mode" [button "" start "Play", span_ [] [text ("Best " <> ms best)]], line about]
    , pane "recipe" (.options.recipe) recipeRows
    , row "" [button "" (Change (\m -> make m.options.recipe [] m)) "Play"]
    ]

recipeRows :: Recipe -> View c () m Msg
recipeRows r =
  div_
    []
    [ heading "Your own map" (button "reset" (change (\old -> defaultRecipe{mapNumber = old.mapNumber})) "Reset")
    , knob "Checkpoints" (2, 40) (fromIntegral (r.sections + 1)) (\x old -> old{sections = round x - 1})
    , difficultyRow "Difficulty at the start" r.easiest (\easiest old -> old{easiest})
    , difficultyRow "Difficulty at the end" r.hardest (\hardest old -> old{hardest})
    , percent "Turns (%)" r.turns (\turns old -> old{turns})
    , percent "Heights (%)" r.heights (\heights old -> old{heights})
    , percent "Obstacles (%)" r.obstacles (\obstacles old -> old{obstacles})
    , row
        "Techs"
        [Html.label_ [] [tickBox (Set.member tech r.allowed) (allow tech), text (ms (techName tech))] | tech <- Set.toList defaultRecipe.allowed]
    , row
        "Seed"
        [ input_ [type_ "number", min_ "0", value_ (ms r.mapNumber), onChange pickNumber]
        , button "" (Change newNumber) "Another map"
        ]
    ]
  where
    change f = setOption (\o -> o{recipe = f o.recipe})
    allow tech new = change (\old -> old{allowed = (if new then Set.insert else Set.delete) tech old.allowed})
    pickNumber typed = change (\old -> old{mapNumber = fromMaybe old.mapNumber (readText (fromMisoString typed))})
    knob name range value set = sliderRow name range 1 value (change . set)
    -- With what the number means: how far off the timing may be, and how wide the checkpoint is.
    difficultyRow name value set = sliderRowWith (ms (decimals 0 value <> meaning)) name (1, 25) 1 value (change . set)
      where
        meaning = ": ±" <> decimals 0 (window / 2) <> " ms error margin, checkpoint " <> decimals 1 width <> " m wide"
        (window, width) = marginsOf r value
    percent name value set = sliderRow name (0, 200) 10 (fromIntegral (round (100 * value) :: Int)) (change . set . (/ 100))

-- | The others in the room: their names, where they are, and how to start their course if it is another one.
friendsOf :: Model -> [(MisoString, MisoString, Maybe (Origin, [Int]))]
friendsOf m = [(ms g.name, place g, elsewhere g) | Just r <- [m.room], g <- Map.elems r.others]
  where
    elsewhere g = (g.heard.start.origin, g.tries) <$ guard (not (isHere m g) && g.heard.start.origin /= FromFile "")
    place g = case g.heard.start.origin of
      _ | isHere m g -> "Checkpoint " <> ms (g.body.now.checkpoint + 1)
      FromFile "" -> "In the menu"
      FromFile file -> ms (maybe file (.about.levelName) (Map.lookup file m.maps))
      Made recipe -> if endless recipe then "Infinite mode" else "Procedural map"

-- | The player's name, and the room or a button to make one.
multiplayer :: Put c -> View c () m Msg
multiplayer pane =
  div_
    []
    [ pane "name" (.options.playerName) $ \name ->
        row "Your name" [input_ [type_ "text", maxlength_ (ms maxNameLength), value_ (ms name), onChange (rename . fromMisoString)]]
    , pane "room" (\m -> (\r -> (ms r.link, r.copied, friendsOf m)) <$> m.room) $ \case
        Nothing -> div_ [] [row "Play with friends" [button "" (EnterRoom True) "Make a room"], box "danger" [text "Everyone in a room can find out the others' IP addresses."]]
        Just (link, copied, friends) ->
          div_ [] $
            row "Room" [button "" (CopyLink link) (if copied then "Copied" else "Copy the link"), button "" (EnterRoom False) "Leave"]
              : map line ["Send this link to your friends. Nobody can join without it.", link]
              ++ [row name (text place : [button "" (enter origin tries) "Join" | Just (origin, tries) <- [elsewhere]]) | (name, place, elsewhere) <- friends]
    ]
  where
    rename new = setOption (\o -> o{playerName = if isBlank new then "Player" else new})
    enter origin tries = case origin of
      Made _ -> Change (goTo origin tries)
      FromFile _ -> Play (goTo origin tries)

-- | The maps to choose from, and beside them the details of one. An upright phone has no room
-- beside them: there the details the player asks for cover the map's picture.
mapSelection :: Put c -> View c () m Msg
mapSelection pane =
  box
    "selection"
    [ pane "details" selectedMap mapDetails
    , pane "maps" (\m -> (askedMap m, (.file) <$> selectedMap m, mapsInOrder (Map.elems m.maps))) $ \(asked, selected, maps) ->
        box "maps" (map (mapTile asked selected) maps)
    ]

-- | The id of the canvas for a map's preview.
previewId :: Text -> MisoString
previewId file = "preview " <> ms file

mapTile :: Maybe Text -> Maybe Text -> GameMap -> View c () m Msg
mapTile asked selected g =
  -- With a key, so that a preview stays with its map.
  div_ [class_ "map", Miso.key_ (ms g.file)] $
    [ button_
        [class_ "start", onClick (Play (playMap g.file))]
        [box "preview" [canvas, box "spinner" []], h2_ [] [text (ms g.about.levelName)], difficultyLine g]
    ]
      ++ concat [[box "about" (aboutMap g), button "info close" (open (Maps Nothing)) "Close"] | asked == Just g.file]
      ++ [button (if selected == Just g.file then "info picked" else "info") (open (Maps (Just g.file))) "Details"]
  where
    canvas = canvas_ [id_ (previewId g.file), width_ (ms (fst previewSize)), height_ (ms (snd previewSize))] []

-- | The map whose details the player asks for.
askedMap :: Model -> Maybe Text
askedMap m = listToMaybe [file | Maps (Just file) <- [m.page]]

-- | The map whose details are shown: the one the player asks for, else the one being played,
-- else the first.
selectedMap :: Model -> Maybe GameMap
selectedMap m = listToMaybe (mapMaybe (`Map.lookup` m.maps) (maybeToList (askedMap m) ++ [m.mapName]) ++ mapsInOrder (Map.elems m.maps))

mapDetails :: Maybe GameMap -> View c () m Msg
mapDetails selected =
  box "details" $
    concat [[h2_ [] [text (ms g.about.levelName)], difficultyLine g] ++ aboutMap g | Just g <- [selected]]

-- | A map's description and the runs on it.
aboutMap :: GameMap -> [View c () m Msg]
aboutMap g =
  [line (ms g.about.description)]
    ++ [line ("Best time " <> ms (clock (minimum1 ((.seconds) <$> runs)))) | Just runs <- [nonEmpty g.runs]]
    ++ [runsGraph runs | Just runs <- [nonEmpty (reverse (take 30 g.runs))], length runs > 1]

-- | A line through the times of the latest runs, the best of them in yellow. The run under the
-- pointer shows its time and date.
runsGraph :: NonEmpty Run -> View c () m Msg
runsGraph runs =
  box "graph" $
    svg_
      [viewBox_ "0 0 220 60"]
      [polyline_ [points_ (ms (unwords (map at points)))], dots points "var(--fg4)", dots (filter ((== bottom) . snd) points) "var(--yellow)"]
      : [div_ [textProp "data-run" (ms (clock r.seconds <> memptyIfTrue (r.date == "") (", " <> r.date)))] [] | r <- toList runs]
  where
    times = (.seconds) <$> runs
    slowest = maximum1 times
    best = minimum1 times
    width = 220 / fromIntegral (length runs)
    points = zip [width / 2, 3 / 2 * width ..] [bottom - (t - best) / max 0.01 (slowest - best) * 40 | t <- toList times]
    bottom = 50
    dots ps colour = path_ [d_ (ms (unwords ["M" <> at p <> "h0" | p <- ps])), stroke_ colour, strokeWidth_ "5"]
    at :: (Double, Double) -> Text
    at (x, y) = show x <> "," <> show y

-- | With a tick if the map has been completed.
difficultyLine :: GameMap -> View c () m Msg
difficultyLine g = div_ [] (text name : [span_ [class_ "completed"] [text " ✓"] | not (null g.runs)])
  where
    name = maybe "" (ms . difficultyName) g.about.difficulty

settings :: Put c -> View c () m Msg
settings pane = optionsPage pane "settings" Settings settingsOptions [pane "schemes" (\m -> (m.options.scheme, m.options.ownSchemes)) schemeRows]

-- | A page, by its name, with the rows of its options, then others, and a button that resets those options once the
-- player has confirmed it.
optionsPage :: Put c -> MisoString -> Page -> [Option] -> [View c () m Msg] -> View c () m Msg
optionsPage pane name page own others = div_ [] (mapMaybe optionRow own ++ others ++ [pane ("reset " <> name) ((== ConfirmReset page) . (.page)) foot])
  where
    optionRow (Option key now set control) = case control of
      Slider label range increment -> Just (pane key (now . (.options)) (\value -> sliderRow label range increment value (setOption . set)))
      Switch label -> Just (pane key (now . (.options)) (\ticked -> row label [tickBox (ticked /= 0) (setOption . set . fromEnum)]))
      Special -> Nothing
    foot confirming =
      box "foot" $
        if confirming
          then -- Cancel is where Reset was, so that a double click resets nothing.
            [button "" (open page) "Cancel", button "danger" (Change (\m -> m{page, options = reset own (defaultOptions m.phone) m.options})) "Yes, reset"]
          else [button "reset" (open (ConfirmReset page)) "Reset to defaults"]

tickBox :: Bool -> (Bool -> Msg) -> View c () m Msg
tickBox ticked set = input_ [type_ "checkbox", checked_ ticked, onChecked (\(Miso.Checked new) -> set new)]

-- | The title of a part of the settings, with something beside it.
heading :: MisoString -> View c () m Msg -> View c () m Msg
heading title beside = box "head" [h2_ [] [text title], beside]

row :: MisoString -> [View c () m Msg] -> View c () m Msg
row name content = box "row" [span_ [] [text name], box "controls" content]

schemeRows :: (Text, [(Text, Scheme)]) -> View c () m Msg
schemeRows (chosen, own) =
  div_ [] $
    row
      "Colorscheme"
      ( [button (if name == chosen then "picked" else "") (setSchemes name own) (ms name) | (name, _) <- builtIn ++ own]
          ++ [button "add" (setOption (\o -> o{scheme = newName, ownSchemes = own ++ [(newName, schemeOf o)]})) "+"]
      )
      : [ row (ms chosen) $
            [ Html.label_ [] [input_ [type_ "color", value_ (ms (toHex (colourOf scheme role))), onChange (recolour role)], text (ms label)]
            | (role, label) <- roles
            ]
              ++ [button "reset" (setSchemes defaultScheme (filter ((/= chosen) . fst) own)) "Delete"]
        | Just scheme <- [lookup chosen own]
        ]
  where
    setSchemes scheme ownSchemes = setOption (\o -> o{scheme, ownSchemes})
    newName = fromMaybe "Custom" (find (`notElem` map fst own) ["Custom " <> show i | i <- [1 .. length own + 1]])
    recolour role hex = setSchemes chosen [(name, if name == chosen then (role, colour) : filter ((/= role) . fst) s else s) | (name, s) <- own]
      where
        colour = fromMaybe 0 (fromHex (T.drop 1 (fromMisoString hex)))

-- | The controls: another page of the menu.
controls :: Put c -> View c () m Msg
controls pane =
  optionsPage
    pane
    "controls"
    Controls
    controlsOptions
    [ pane "capture" (\m -> [ms name | Rebinding c <- [m.page], (command, name, _) <- commands, command == c]) $ \names ->
        div_
          []
          [ -- Over the whole menu, so that a mouse button being bound clicks nothing.
          box
            "capture"
            [ line ("Press a key or mouse button for \"" <> name <> "\".")
            , line "Hold several to bind them together. Esc cancels."
            ]
          | name <- names
          ]
    , pane "bindings" (.options.bindings) keyRows
    ]

keyRows :: Bindings -> View c () m Msg
keyRows bindings =
  div_ [] $
    [row (ms name) (map (key c) (chordsOf c bindings) ++ [add c]) | (c, name, _) <- commands]
      ++ [row "Pause" [span_ [class_ "fixed"] [text "Esc"]]]
      ++ [box "note" [text "Orange keys do more than one thing."] | any (isShared bindings . snd) bindings]
  where
    key c chord =
      button (if isShared bindings chord then "key shared" else "key") (setOption (\o -> o{bindings = delete (c, chord) o.bindings})) (ms (chordName chord))
    add c = button "add" (open (Rebinding c)) "+"

-- | A slider over a range in steps, with its value now and what a move does.
sliderRow :: MisoString -> (Double, Double) -> Double -> Double -> (Double -> Msg) -> View c () m Msg
sliderRow name range increment value = sliderRowWith (ms value) name range increment value

-- | The same with another text for the value.
sliderRowWith :: MisoString -> MisoString -> (Double, Double) -> Double -> Double -> (Double -> Msg) -> View c () m Msg
sliderRowWith shown name (lo, hi) increment value moved =
  row
    name
    [ input_ [type_ "range", min_ (ms lo), max_ (ms hi), step_ (ms increment), value_ (ms value), onInput (moved . fromMisoString)]
    , span_ [] [text shown]
    ]

-- | Frame timing for the HUD.
frameTiming :: FrameStats -> View a b model action
frameTiming s =
  div_
    [class_ "frames"]
    [ stat ("budget " <> decimals 2 b <> " ms (" <> decimals 0 (1000 / b) <> " Hz)")
    , stat ("worst in 1 s " <> decimals 2 worst <> " ms")
    , stat ("draw " <> decimals 2 s.drawMs <> " ms")
    , stat (show (length s.missed) <> " missed in 10 s, " <> show s.missedTotal <> " in all")
    , -- The gaps of the last 2 s, oldest on the left; the line is the budget.
      svg_
        [viewBox_ ("0 0 " <> show width <> " 30"), fill_ "none"]
        [ polyline_ [points_ (graphed [(0, b), (width, b)]), stroke_ "var(--fg4)"]
        , polyline_ [points_ (graphed (zip [width, width - 1 ..] (map snd s.gaps))), stroke_ "var(--yellow)"]
        ]
    ]
  where
    stat content = div_ [] [text (ms (content :: Text))]
    b = budget s
    worst = foldl' max 0 [g | (at, g) <- s.gaps, at > maybe 0 fst (listToMaybe s.gaps) - 1000]
    width = 300 :: Int
    -- Three budgets fill the height.
    graphed ps = ms (unwords [show x <> "," <> show (30 - min 30 (10 * g / b)) | (x, g) <- ps])
