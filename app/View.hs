{-# LANGUAGE OverloadedStrings #-}

-- | The page around the canvas: the HUD, the menu with its settings, and the touch buttons.
module View (
  Put,
  Msg (..),
  shownPage,
  viewPage,
  showLive,
) where

import Control.Monad (guard)
import Data.List (delete, find, (!?))
import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import FrameStats qualified
import Input (Raw)
import Miso (DOMRef, View, text)
import Miso qualified
import Miso.CSS qualified as CSS
import Miso.Html.Element hiding (label_)
import Miso.Html.Element qualified as Html
import Miso.Html.Event
import Miso.Html.Property
import Miso.Property (textProp)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.Svg.Element (path_, polyline_)
import Miso.Svg.Property (d_, points_, strokeWidth_, stroke_, viewBox_)
import Model
import Mparkour.Bindings
import Mparkour.Config (gaCooldown)
import Mparkour.Ghosts (Ghost (..), Log (..), Origin (..), Start (..))
import Mparkour.Level
import Mparkour.Math
import Mparkour.Procedural (Making (..), Recipe (..), defaultRecipe, marginsOf, techName)
import Mparkour.Scheme
import Mparkour.Sim
import Mparkour.Ways (Route (..), describe)
import Render (Scene3D)
import Storage (Options (..), Switch (..), defaultOptions, gaSwitch, schemeOf, switches)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Web qualified

-- | Puts a part in the page: its name, what it shows of the game, and how. Miso only builds a
-- part again when what it shows changes: building all of the page takes longer than a frame.
type Put c = forall a m. (Eq a) => MisoString -> (Model -> a) -> (a -> View c () a Msg) -> View c () m Msg

data Msg
  = -- | A part of the page is there.
    Mounted
  | -- | Shows the game as it is now in a part of the page.
    Refresh
  | -- | A new frame: its time, the input since the last one, and the look now (yaw and pitch).
    Frame Double [Raw] (Double, Double)
  | -- | Draws the frame of this time.
    Draw Double
  | -- | That is done, and took so many ms.
    Drawn Double Double
  | -- | Some work on the procedural map is done: how far it is now, and the work to come.
    Worked [Making]
  | -- | Brings the page and the browser up to date with the game.
    Tell
  | -- | A new canvas, for this colorscheme.
    NewCanvas Scheme DOMRef
  | NewScene Scene3D
  | -- | Starts or resumes playing, after a change.
    Play (Model -> Model)
  | -- | Starts making a procedural map.
    Make (Model -> Model)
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

-- | Everything on the controls page back to its default.
resetControls :: Model -> Model
resetControls m = m{page = Controls, options = m.options{sensitivity = d.sensitivity, toggleGa = d.toggleGa, bindings = d.bindings}}
  where
    d = defaultOptions m.phone

-- | Everything on the settings page back to its default, but for the player's own schemes.
resetSettings :: Model -> Model
resetSettings m = m{page = Settings, options = (defaultOptions m.phone){playerName = o.playerName, recipe = o.recipe, ownSchemes = o.ownSchemes, sensitivity = o.sensitivity, toggleGa = o.toggleGa, bindings = o.bindings}}
  where
    o = m.options

-- | The page of the menu that is open, without what is open on it, and whether a map has been
-- picked, so that there is a run to resume.
shownPage :: Model -> Maybe (Page, Bool)
shownPage m =
  (,picked m) <$> case m.page of
    _ | m.playing || isJust m.making -> Nothing
    Starting -> Nothing
    Invited -> Nothing
    Controls -> Just Controls
    Maps _ -> Just (Maps Nothing)
    Rebinding _ -> Just Controls
    ConfirmReset page -> Just page
    Procedural -> Just Procedural
    Multiplayer -> Just Multiplayer
    Settings -> Just Settings

-- | Everything. The menu's pages stay, hidden, so that opening one is fast.
viewPage :: Put c -> Maybe (Page, Bool) -> View c () m Msg
viewPage put shown =
  box
    "game"
    [ div_ [class_ (if any snd shown then "menu" else "menu rainy"), hidden_ (isNothing shown)] $
        navigation put shown : [div_ [class_ "page", hidden_ (fmap fst shown /= Just page)] [content] | (page, content) <- pages]
    , -- With a key, so that another scheme gets a new canvas with a new scene.
      put "canvas" (schemeOf . (.options)) (\scheme -> div_ [] [canvas_ [id_ "view", Miso.key_ (ms (show scheme)), Miso.onCreatedWith (NewCanvas scheme)] []])
    , put "hud" hudOf hud
    ]
  where
    pages =
      [ (Maps Nothing, mapSelection put)
      , (Procedural, procedural put)
      , (Multiplayer, multiplayer put)
      , (Settings, settings put)
      , (Controls, controls put)
      ]

-- | The menu's buttons, beside each of its pages.
navigation :: Put c -> Maybe (Page, Bool) -> View c () m Msg
navigation put shown =
  box "nav" $
    (if any snd shown then [button "" (Play id) "Resume", to (Maps Nothing) "Maps"] else [to (Maps Nothing) "Play"])
      ++ [to Procedural "Procedural", to Multiplayer "Multiplayer", to Controls "Controls", to Settings "Settings"]
      ++ [put "problems" problems (div_ [] . map (box "problem" . pure . text))]
  where
    to page = button (if fmap fst shown == Just page then "picked" else "") (open page)

-- | What the menu warns of.
problems :: Model -> [MisoString]
problems m = maybeToList m.problem ++ ["Your browser blocks storage for this page, so your settings and runs won't be saved." | not m.canSave]

-- | Shows what changes in almost every frame, without miso: 'hud' leaves these empty.
showLive :: Model -> IO ()
showLive m = Web.showNumbers (ms (clock (runSeconds p))) (round m.fps.average) (isJust p.ga) (p.cooldown > 0) (round (100 * clamp01 gaFill))
  where
    -- The GA meter: charge while flying, else the cooldown. Empty with no GA left.
    p = m.cur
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
touchButtons =
  box
    "touch"
    ( button_ [id_ "pause", onClick (open Settings)] [text "☰"]
        : button_ [id_ "joystick"] [text "Move"]
        : [ button_ [id_ (ms (show c))] [text label]
          | (c, label) <- [(BackToCheckpoint, "Reset"), (Act Beam, "Beam"), (Act Crouch, "Crouch"), (Act GA, "GA"), (Act Jump, "Jump")]
          ]
    )

-- | What the HUD shows, but for what 'showLive' does. The last three only while playing: in the
-- menu the HUD would hold up the answer to a click.
data Hud = Hud
  { gaReady :: Bool
  , progress :: Progress
  , notices :: [(MisoString, MisoString)]
  -- ^ Boxes, each with its class.
  , hint :: Maybe (String, Bindings)
  -- ^ With the keys to put in it.
  , ways :: Maybe ([(MisoString, Bool)], [MisoString])
  -- ^ The ways to the next checkpoint, with the one the player looks at, and more about them.
  , wrong :: Maybe String
  -- ^ What was the most off in the last try at one.
  , friends :: [MisoString]
  -- ^ The others in the room, and where they are.
  , timing :: Maybe FrameStats.FrameStats
  , touch :: Bool
  , invited :: Bool
  -- ^ Whether a click anywhere starts the map.
  , loading :: Maybe (Int, Int, Double)
  -- ^ How many checkpoints there are of a map in the making, how many it will have, and how
  --     full the bar is, up to 1.
  }
  deriving stock (Eq)

-- | The numbers around the time.
data Progress
  = Infinite {reached :: Int, best :: Int}
  | OnMap {checkpoint :: Int, skippedFrom :: Maybe Int, checkpoints :: Int, deaths :: Int}
  deriving stock (Eq)

hudOf :: Model -> Hud
hudOf m =
  Hud
    { gaReady = canGa (levelOf m) p
    , progress =
        if isJust m.infinite
          then Infinite{reached = p.checkpoint, best = m.bestScore}
          else
            OnMap
              { checkpoint = p.checkpoint + 1
              , skippedFrom = (+ 1) . (.checkpoint) <$> p.skippedFrom
              , checkpoints = length m.course.level.checkpoints
              , deaths = p.deaths
              }
    , notices
    , hint = (hint, m.options.bindings) <$ guard m.playing
    , ways = waysOf m.options.bindings <$> (guard m.playing >> m.guide)
    , wrong = guard m.playing >> m.wrong
    , friends = [name <> ": " <> place | (name, place, _) <- friendsOf m]
    , timing = m.frames <$ guard (m.playing && m.options.showFrames)
    , touch = m.playing && m.phone
    , invited = m.page == Invited
    , loading = (\made -> (length made.made + 1, m.options.recipe.sections + 1, m.loaded)) <$> (listToMaybe =<< m.making)
    }
  where
    p = m.cur
    notices =
      [("gaunlimited", "∞") | p.gaLeft == Unlimited]
        ++ [("orbnotice", missingOrbs n) | Just n <- [p.orbNotice]]
        ++ [("problem", e) | Just e <- [m.problem]]
        ++ [("hint", finished <> freeMode) | m.playing, isJust p.finishedAt]
    missingOrbs n = "Pick up the " <> (if n.orbsNeed == 1 then "orb" else "orbs") <> ". " <> ms n.orbsHave <> "/" <> ms n.orbsNeed
    finished
      | isJust p.skippedFrom = "Finished, but with skipped checkpoints. "
      | otherwise = "Finished in " <> ms (clock (runSeconds p)) <> ". "
    freeMode = "Free mode: the ground is safe and GA is unlimited. " <> keysFor RestartRun m.options.bindings <> " to run again"
    hint
      | isJust m.infinite, p.checkpoint > 0 = ""
      | isJust m.infinite = maybe "" (\n -> "You reached " <> checkpointCount n <> ". ") m.lastScore <> "How far can you get? One reset ends the run."
      | otherwise = maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint)

waysOf :: Bindings -> Guide -> ([(MisoString, Bool)], [MisoString])
waysOf bindings g = case pickedWay g of
  Just (i, _) ->
    ( [(ms (printf "%.2f s  %s" r.seconds (describe r.way) :: String), i == k) | (k, r) <- zip [0 ..] found]
    , [mconcat [keysFor NextWay bindings <> " for another way, " | length found > 1] <> keysFor ShowWays bindings <> " to hide"]
    )
  Nothing -> ([], [if null (drop 1 g.ways) then "Found no way with one GA." else "Looking for ways..."])
  where
    found = concat (take 1 g.ways)

hud :: Hud -> View c () m Msg
hud h =
  box "hud" $
    [ box ("crosshair" <> if h.gaReady then " ready" else "") []
    , box "status" $
        [notice above, div_ [id_ "time"] [], line below, div_ [id_ "fps"] []]
          ++ map line h.friends
          ++ [FrameStats.view f | Just f <- [h.timing]]
    , div_ [id_ "gameter"] [div_ [id_ "gafill"] []]
    ]
      ++ map notice h.notices
      ++ [notice ("hint", ms (unwords (map (onKeys bindings) (words hint)))) | Just (hint@(_ : _), bindings) <- [h.hint]]
      ++ [ box "ways" ([div_ [class_ (if chosen then "picked" else "")] [text way] | (way, chosen) <- ways] ++ [box "wrong" [text ("Last try: " <> ms wrong)] | Just wrong <- [h.wrong]] ++ map (box "more" . pure . text) more)
         | Just (ways, more) <- [h.ways]
         ]
      ++ [touchButtons | h.touch]
      ++ [button "invitation" (Play id) "Click to play" | h.invited]
      ++ [ box "loading" [div_ [] [text ("Making the map: " <> ms made <> " / " <> ms wanted <> " checkpoints")], div_ [class_ "bar"] [div_ [CSS.style_ [CSS.transform ("scaleX(" <> ms (show done) <> ")")]] []], button "" (Change (\m -> m{making = Nothing})) "Cancel"]
         | Just (made, wanted, done) <- [h.loading]
         ]
  where
    notice (class', content) = box class' [text content]
    (above, below) = case h.progress of
      Infinite{reached, best} -> (("score", ms reached), "Best " <> ms best)
      OnMap{checkpoint, skippedFrom, checkpoints, deaths} ->
        let from = maybe "" (\n -> " (" <> ms n <> ")") skippedFrom
         in (("", "Checkpoint " <> ms checkpoint <> from <> " / " <> ms checkpoints), "Deaths " <> ms deaths)
    onKeys bindings = \case
      "Shift" -> shortNames (Act GA) bindings
      "Space" -> shortNames (Act Jump) bindings
      w -> w

checkpointCount :: Int -> String
checkpointCount n = show n <> (if n == 1 then " checkpoint" else " checkpoints")

-- | A command's keys, for text.
keysFor :: Command -> Bindings -> MisoString
keysFor c = ms . shortNames c

clock :: Double -> String
clock s = show minutes <> ":" <> twoDigits seconds <> "." <> twoDigits hundredths
  where
    -- In whole numbers: printf and divMod' of a Double are slow, and this runs every frame.
    (wholeSeconds, hundredths) = (round (100 * s) :: Int) `quotRem` 100
    (minutes, seconds) = wholeSeconds `quotRem` 60
    twoDigits n = [c | n < 10, c <- "0"] <> show n

-- | The infinite mode, and maps made of random sections as the player wants them.
procedural :: Put c -> View c () m Msg
procedural put =
  div_
    []
    [ put "infinite" (.bestScore) $ \best ->
        div_ [] [row "Infinite mode" [button "" (Play startInfinite) "Play", span_ [] [text ("Best " <> ms best)]], line "Random sections that get harder and never end. One reset ends the run."]
    , put "recipe" (.options.recipe) recipeRows
    , row "" [button "" (Make startProcedural) "Play"]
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
        [ Html.label_ [] [input_ [type_ "checkbox", checked_ (Set.member tech r.allowed), onChecked (\(Miso.Checked new) -> change (\old -> old{allowed = (if new then Set.insert else Set.delete) tech old.allowed}))], text (ms (techName tech))]
        | tech <- Set.toList defaultRecipe.allowed
        ]
    , row
        "Seed"
        [ input_ [type_ "number", min_ "0", value_ (ms r.mapNumber), onChange (\typed -> change (\old -> old{mapNumber = fromMaybe old.mapNumber (readMaybe (fromMisoString typed))}))]
        , button "" (Change newNumber) "Another map"
        ]
    ]
  where
    change f = setOption (\o -> o{recipe = f o.recipe})
    knob name range value set = sliderRow name range 1 value (\x o -> o{recipe = set x o.recipe})
    -- With what the number means: how far off the timing may be, and how wide the checkpoint is.
    difficultyRow name value set = sliderRowWith (ms (printf "%.0f: ±%.0f ms error margin, checkpoint %.1f m wide" value (window / 2) width :: String)) name (1, 25) 1 value (\x o -> o{recipe = set x o.recipe})
      where
        (window, width) = marginsOf r value
    percent name value set = sliderRow name (0, 200) 10 (100 * value) (\x o -> o{recipe = set (x / 100) o.recipe})

-- | The others in the room: their names, where they are, and their course if it is another one.
friendsOf :: Model -> [(MisoString, MisoString, Maybe Origin)]
friendsOf m = [(ms g.name, place g, if isHere m g || origin == FromFile "" then Nothing else Just origin) | Just r <- [m.room], g <- Map.elems r.others, let origin = g.heard.start.origin]
  where
    place g = case g.heard.start.origin of
      _ | isHere m g -> "Checkpoint " <> ms (g.now.checkpoint + 1)
      FromFile "" -> "In the menu"
      FromFile file -> maybe (ms file) (ms . (.mapLevel.levelName)) (Map.lookup (ms file) m.maps)
      Endless _ _ -> "Infinite mode"
      Made _ -> "Procedural map"

-- | The player's name, and the room or a button to make one.
multiplayer :: Put c -> View c () m Msg
multiplayer put =
  div_
    []
    [ put "name" (.options.playerName) $ \name ->
        row "Your name" [input_ [type_ "text", maxlength_ "16", value_ (ms name), onChange (\typed -> setOption (\o -> o{playerName = fromMisoString typed}))]]
    , put "room" (\m -> (\r -> (r.link, r.copied, friendsOf m)) <$> m.room) $ \case
        Nothing -> div_ [] [row "Play with friends" [button "" (EnterRoom True) "Make a room"], box "danger" [text "Everyone in a room can find out the others' IP addresses."]]
        Just (link, copied, friends) ->
          div_ [] $
            [row "Room" [button "" (CopyLink link) (if copied then "Copied" else "Copy the link"), button "" (EnterRoom False) "Leave"], line "Send this link to your friends. Nobody can join without it.", line link]
              ++ [row name (text place : [button "" (join origin) "Join" | Just origin <- [elsewhere]]) | (name, place, elsewhere) <- friends]
    ]
  where
    join origin = case origin of
      Made _ -> Make (goTo origin)
      FromFile _ -> Play (goTo origin)
      Endless _ _ -> Play (goTo origin)

-- | The maps to choose from, and beside them the details of one. An upright phone has no room
-- beside them: there the details the player asks for cover the map's picture.
mapSelection :: Put c -> View c () m Msg
mapSelection put =
  box
    "selection"
    [ put "details" selectedMap mapDetails
    , put "maps" (\m -> (askedMap m, (.file) <$> selectedMap m, mapsInOrder (Map.elems m.maps))) $ \(asked, selected, maps) ->
        box "maps" (map (mapTile asked selected) maps)
    ]

mapTile :: Maybe MisoString -> Maybe MisoString -> GameMap -> View c () m Msg
mapTile asked selected g =
  box "map" $
    [ button_
        [class_ "start", onClick (Play (playMap g.file))]
        [img_ [src_ g.picture], h2_ [] [text (ms g.mapLevel.levelName)], difficultyLine g]
    ]
      ++ concat [[box "about" (aboutMap g), button "info close" (open (Maps Nothing)) "Close"] | asked == Just g.file]
      ++ [button (if selected == Just g.file then "info picked" else "info") (open (Maps (Just g.file))) "Details"]

-- | The map whose details the player asks for.
askedMap :: Model -> Maybe MisoString
askedMap m = listToMaybe [file | Maps (Just file) <- [m.page]]

-- | The map whose details are shown: the one the player asks for, else the one being played,
-- else the first.
selectedMap :: Model -> Maybe GameMap
selectedMap m = listToMaybe (mapMaybe (`Map.lookup` m.maps) (maybeToList (askedMap m) ++ [m.mapName]) ++ mapsInOrder (Map.elems m.maps))

mapDetails :: Maybe GameMap -> View c () m Msg
mapDetails selected =
  box "details" $
    concat [[h2_ [] [text (ms g.mapLevel.levelName)], difficultyLine g] ++ aboutMap g | Just g <- [selected]]

-- | A map's description and the runs on it.
aboutMap :: GameMap -> [View c () m Msg]
aboutMap g =
  [line (ms g.mapLevel.description)]
    ++ [line ("Best time " <> ms (clock (minimum ((.seconds) <$> runs)))) | Just runs <- [nonEmpty g.runs]]
    ++ [runsGraph runs | Just runs <- [nonEmpty (reverse (take 30 g.runs))], length runs > 1]

-- | A line through the times of the latest runs, the best of them in yellow. The run under the
-- pointer shows its time and date.
runsGraph :: NonEmpty Run -> View c () m Msg
runsGraph runs =
  box "graph" $
    svg_
      [viewBox_ "0 0 220 60"]
      [polyline_ [points_ (ms (unwords (map at points)))], dots points "var(--fg4)", dots (filter ((== bottom) . snd) points) "var(--yellow)"]
      : [div_ [textProp "data-run" (ms (clock r.seconds <> concat [", " <> r.date | r.date /= ""]))] [] | r <- toList runs]
  where
    times = (.seconds) <$> runs
    slowest = maximum times
    best = minimum times
    width = 220 / fromIntegral (length runs)
    points = zip [width / 2, 3 / 2 * width ..] [bottom - (t - best) / max 0.01 (slowest - best) * 40 | t <- toList times]
    bottom = 50
    dots ps colour = path_ [d_ (ms (unwords ["M" <> at p <> "h0" | p <- ps])), stroke_ colour, strokeWidth_ "5"]
    at :: (Double, Double) -> String
    at (x, y) = show x <> "," <> show y

-- | With a tick if the map has been completed.
difficultyLine :: GameMap -> View c () m Msg
difficultyLine g = div_ [] (text name : [span_ [class_ "completed"] [text " ✓"] | not (null g.runs)])
  where
    name = maybe "" (ms . difficultyName) g.mapLevel.difficulty

settings :: Put c -> View c () m Msg
settings put =
  div_
    []
    [ put "options" (\Model{options = o} -> (o.fov, o.volume, map (`isOn` o) switches)) optionRows
    , put "schemes" (\m -> (m.options.scheme, m.options.ownSchemes)) schemeRows
    , put "tuning" (.options.curve) curveRows
    , put "reset settings" ((== ConfirmReset Settings) . (.page)) (resetRow Settings resetSettings)
    ]

-- | Resets a page, once the player has confirmed it.
resetRow :: Page -> (Model -> Model) -> Bool -> View c () m Msg
resetRow page reset confirming =
  box "foot" $
    if confirming
      then -- Cancel is where Reset was, so that a double click resets nothing.
        [button "" (open page) "Cancel", button "danger" (Change reset) "Yes, reset"]
      else [button "reset" (open (ConfirmReset page)) "Reset to defaults"]

-- | The title of a part of the settings, with something beside it.
heading :: MisoString -> View c () m Msg -> View c () m Msg
heading title beside = box "head" [h2_ [] [text title], beside]

row :: MisoString -> [View c () m Msg] -> View c () m Msg
row name content = box "row" [span_ [] [text name], box "controls" content]

optionRows :: (Double, Double, [Bool]) -> View c () m Msg
optionRows (fov, volume, areOn) =
  div_ [] $
    [ sliderRow "FOV" (80, 120) 1 fov (\x o -> o{fov = x})
    , sliderRow "Volume" (0, 100) 5 volume (\x o -> o{volume = x})
    ]
      ++ zipWith switchRow switches areOn

switchRow :: Switch -> Bool -> View c () m Msg
switchRow s on = row s.label [input_ [type_ "checkbox", checked_ on, onChecked (\(Miso.Checked new) -> setOption (s.turn new))]]

schemeRows :: (String, [(String, Scheme)]) -> View c () m Msg
schemeRows (chosen, own) =
  div_ [] $
    row
      "Colorscheme"
      ( [button (if name == chosen then "picked" else "pick") (setSchemes name own) (ms name) | (name, _) <- builtIn ++ own]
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
    recolour role hex = setSchemes chosen [(name, if name == chosen then map change s else s) | (name, s) <- own]
      where
        change (r, c) = (r, if r == role then colour else c)
        colour = fromMaybe 0 (readMaybe ("0x" <> drop 1 (fromMisoString hex)))

-- | The controls: another page of the menu.
controls :: Put c -> View c () m Msg
controls put =
  div_
    []
    [ put "capture" (\m -> [name | Rebinding c <- [m.page], Just name <- [lookup c commandNames]]) $ \names ->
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
    , put "keys" (\m -> (m.options.sensitivity, m.options.toggleGa, m.options.bindings)) controlRows
    , put "reset controls" ((== ConfirmReset Controls) . (.page)) (resetRow Controls resetControls)
    ]

controlRows :: (Double, Bool, Bindings) -> View c () m Msg
controlRows (sensitivity, toggleGa, bindings) =
  div_ [] $
    [ sliderRow "Mouse sensitivity" (0.5, 6) 0.1 sensitivity (\x o -> o{sensitivity = x})
    , switchRow gaSwitch toggleGa
    ]
      ++ [row name (map (key c) (chordsOf c bindings) ++ [add c]) | (c, name) <- commandNames]
      ++ [row "Pause" [span_ [class_ "fixed"] [text "Esc"]]]
      ++ [box "note" [text "Orange keys do more than one thing."] | any (isShared bindings . snd) bindings]
  where
    key c chord =
      button (if isShared bindings chord then "key shared" else "key") (setOption (\o -> o{bindings = delete (c, chord) o.bindings})) (ms (chordName chord))
    add c = button "add" (open (Rebinding c)) "+"

-- | What the menu calls each command, in order.
commandNames :: [(Command, MisoString)]
commandNames =
  [ (Act Forward, "Forward")
  , (Act StrafeLeft, "Left")
  , (Act Back, "Back")
  , (Act StrafeRight, "Right")
  , (Act GA, "GA")
  , (Act Jump, "Jump")
  , (TapJump, "Tap jump")
  , (Act Crouch, "Crouch")
  , (Act Beam, "Beam")
  , (BackToCheckpoint, "Reset to checkpoint")
  , (RestartRun, "Restart run")
  , (SkipBack, "Previous checkpoint")
  , (SkipForward, "Next checkpoint")
  , (ShowWays, "Show or hide the fastest way")
  , (NextWay, "Another way")
  ]

-- | Sliders for the GA curve.
curveRows :: GaCurve -> View c () m Msg
curveRows curve =
  div_
    []
    [ heading "GA curve" (button "reset" (setOption (\o -> o{curve = defaultGaCurve})) "Reset")
    , knob "Flight speed (m/s)" (8, 40) 0.5 (.gcSpeed) (\v c -> c{gcSpeed = v})
    , knob "Turn acceleration (m/s²)" (20, 1000) 5 (.gcAccel) (\v c -> c{gcAccel = v})
    , knob "Ease-out rate (1/s)" (0.5, 8) 0.05 (.gcEase) (\v c -> c{gcEase = v})
    , knob "Release speed (m/s)" (0, 15) 0.1 (.gcRelease) (\v c -> c{gcRelease = v})
    ]
  where
    knob name range increment value set = sliderRow name range increment (value curve) (\x o -> o{curve = set x o.curve})

-- | A slider over a range in steps, with its value now and what it sets.
sliderRow :: MisoString -> (Double, Double) -> Double -> Double -> (Double -> Options -> Options) -> View c () m Msg
sliderRow name range increment value = sliderRowWith (ms value) name range increment value

-- | The same with another text for the value.
sliderRowWith :: MisoString -> MisoString -> (Double, Double) -> Double -> Double -> (Double -> Options -> Options) -> View c () m Msg
sliderRowWith shown name (lo, hi) increment value set =
  row
    name
    [ input_ [type_ "range", min_ (ms lo), max_ (ms hi), step_ (ms increment), value_ (ms value), onInput (setOption . set . fromMisoString)]
    , span_ [] [text shown]
    ]
