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
import Data.List.NonEmpty (nonEmpty)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust)
import FrameStats qualified
import Input (Raw)
import Miso (DOMRef, View, text)
import Miso qualified
import Miso.Html.Element hiding (label_)
import Miso.Html.Element qualified as Html
import Miso.Html.Event
import Miso.Html.Property
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Model
import Mparkour.Bindings
import Mparkour.Config (gaCooldown)
import Mparkour.Level
import Mparkour.Math
import Mparkour.Scheme
import Mparkour.Sim
import Render (Scene3D)
import Storage (Options (..), Switch (..), defaultOptions, schemeOf, switches)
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
  | -- | Brings the page and the browser up to date with the game.
    Tell
  | -- | A new canvas, for this colorscheme.
    NewCanvas Scheme DOMRef
  | NewScene Scene3D
  | -- | Starts or resumes playing, after a change.
    Play (Model -> Model)
  | Change (Model -> Model)
  | -- | A change at a time, after the input until then.
    Changed Double [Raw] (Model -> Model)

open :: Page -> Msg
open page = Change (\m -> m{page})

setOption :: (Options -> Options) -> Msg
setOption f = Change (\m -> m{options = f m.options})

-- | Everything on the settings page back to its default, but for the player's own schemes.
resetSettings :: Model -> Model
resetSettings m = m{page = Settings, options = (defaultOptions m.phone){curve = m.options.curve, ownSchemes = m.options.ownSchemes}}

-- | The page of the menu that is open, without what is open on it.
shownPage :: Model -> Maybe Page
shownPage m = case m.page of
  _ | m.playing -> Nothing
  Starting -> Nothing
  MainMenu -> Just MainMenu
  Maps _ -> Just (Maps Nothing)
  _settings -> Just Settings

-- | Everything. The menu's pages stay, hidden, so that opening one is fast.
viewPage :: Put c -> Maybe Page -> View c () m Msg
viewPage put shown =
  box "game" $
    [div_ [hidden_ (shown /= Just page)] [content] | (page, content) <- pages]
      ++ [ -- With a key, so that another scheme gets a new canvas with a new scene.
           put "canvas" (schemeOf . (.options)) (\scheme -> div_ [] [canvas_ [id_ "view", Miso.key_ (ms (show scheme)), Miso.onCreatedWith (NewCanvas scheme)] []])
         , put "hud" hudOf hud
         ]
  where
    pages =
      [ (Maps Nothing, mapSelection put)
      , (Settings, put "settings" (.page) (settings put))
      , (MainMenu, put "menu" (\m -> (m.simClock > 0, isJust m.infinite, m.bestScore, m.options.toggleGa, m.options.bindings)) (menu put))
      ]

-- | Shows what changes in almost every frame, without miso: 'hud' leaves these empty.
showLive :: Model -> IO ()
showLive m = Web.showNumbers (ms (clock (runSeconds p))) (round m.fps) (isJust p.ga) (p.cooldown > 0) (round (100 * clamp01 gaFill))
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

-- | A page of the menu in a panel, with a way back.
panel :: MisoString -> MisoString -> [View c () m Msg] -> View c () m Msg
panel class' title content = box "menu" [box class' (box "head" [h1_ [] [text title], button "back" (open MainMenu) "Back"] : content)]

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
  , timing :: Maybe FrameStats.FrameStats
  , touch :: Bool
  }
  deriving stock (Eq)

-- | The numbers around the time.
data Progress
  = Infinite {reached :: Int, best :: Int}
  | OnMap {checkpoint :: Int, checkpoints :: Int, deaths :: Int}
  deriving stock (Eq)

hudOf :: Model -> Hud
hudOf m =
  Hud
    { gaReady = canGa (levelOf m) p
    , progress =
        if isJust m.infinite
          then Infinite{reached = p.checkpoint, best = m.bestScore}
          else OnMap{checkpoint = p.checkpoint + 1, checkpoints = length m.course.level.checkpoints, deaths = p.deaths}
    , notices
    , hint = (hint, m.options.bindings) <$ guard m.playing
    , timing = m.frames <$ guard (m.playing && m.options.showFrames)
    , touch = m.playing && m.phone
    }
  where
    p = m.cur
    notices =
      [("gaunlimited", "∞") | p.gaLeft == Unlimited]
        ++ [("orbnotice", "Pick up the " <> (if n.orbsNeed == 1 then "orb" else "orbs") <> ". " <> ms n.orbsHave <> "/" <> ms n.orbsNeed) | Just n <- [p.orbNotice]]
        ++ [("maperror", "The map didn't load: " <> e) | Just e <- [m.mapError]]
        ++ [("hint", "Finished in " <> ms (clock (runSeconds p)) <> ". " <> freeMode) | m.playing, isJust p.finishedAt]
    freeMode = "Free mode: the ground is safe and GA is unlimited. " <> keysFor RestartRun m.options.bindings <> " to run again"
    hint
      | isJust m.infinite, p.checkpoint > 0 = ""
      | isJust m.infinite = maybe "" (\n -> "You reached " <> checkpointCount n <> ". ") m.lastScore <> "How far can you get? One reset ends the run."
      | otherwise = maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint)

hud :: Hud -> View c () m Msg
hud h =
  box "hud" $
    [ box ("crosshair" <> if h.gaReady then " ready" else "") []
    , box "status" $
        [notice above, div_ [id_ "time"] [], line below, div_ [id_ "fps"] []]
          ++ [FrameStats.view f | Just f <- [h.timing]]
    , div_ [id_ "gameter"] [div_ [id_ "gafill"] []]
    ]
      ++ map notice h.notices
      ++ [notice ("hint", ms (unwords (map (onKeys bindings) (words hint)))) | Just (hint@(_ : _), bindings) <- [h.hint]]
      ++ [touchButtons | h.touch]
  where
    notice (class', content) = box class' [text content]
    (above, below) = case h.progress of
      Infinite{reached, best} -> (("score", ms reached), "Best " <> ms best)
      OnMap{checkpoint, checkpoints, deaths} -> (("", "Checkpoint " <> ms checkpoint <> " / " <> ms checkpoints), "Deaths " <> ms deaths)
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

-- | Takes whether a map or the infinite mode was started, the best infinite run, and two options.
menu :: Put c -> (Bool, Bool, Int, Bool, Bindings) -> View c () m Msg
menu put (started, infinite, bestScore, toggleGa, bindings) =
  box
    "menu"
    [ h1_ [] [text "mparkour"]
    , p_ [] [text "Reach every checkpoint. Touching the ground outside a checkpoint will reset you."]
    , box "buttons" $
        (if started then [button "play" (Play id) "Resume", button "" maps "Maps"] else [button "play" maps "Play"])
          ++ [button "" (Play startInfinite) "Infinite mode" | not infinite]
          ++ [button "" (open Settings) "Settings"]
    , box
        "controls"
        [ table_
            []
            [ tr_ [] [td_ [] [text k], td_ [] [text v]]
            | (k, v) <-
                [ ("Mouse", "Look")
                , (Miso.String.unwords (map ((`keysFor` bindings) . Act) [Forward, StrafeLeft, Back, StrafeRight]), "Move")
                , (keysFor (Act GA) bindings <> (if toggleGa then "" else " (hold)"), "fly to the crystal. This is called GA")
                , (keysFor (Act Jump) bindings, "Jump. Hold in the air to glide. in GA: slingshot where you are looking. ")
                , (keysFor (Act Crouch) bindings, "Crouch. in GA: superjump")
                , (keysFor (Act Beam) bindings, "Beam the crystal to keep it targeted without sight for 1.5s")
                , (keysFor BackToCheckpoint bindings, "Reset to the last checkpoint")
                , (keysFor RestartRun bindings, "Restart the whole run")
                , ("Esc", "Pause")
                ]
            ]
        ]
    , p_ [] [text ("Best infinite run: " <> ms (checkpointCount bestScore) <> ".") | bestScore > 0]
    , put "tuning" (.options.curve) tuning
    ]
  where
    maps = open (Maps Nothing)

-- | The maps to choose from, and beside them the details of one: another page of the menu.
mapSelection :: Put c -> View c () m Msg
mapSelection put =
  panel
    "panel wide"
    "Maps"
    [ box
        "selection"
        [ put "details" (\m -> (`Map.lookup` m.maps) =<< details m) mapDetails
        , put "maps" (\m -> (details m, mapsInOrder m)) (\(selected, maps) -> box "maps" (map (mapTile selected) maps))
        ]
    ]

mapTile :: Maybe MisoString -> GameMap -> View c () m Msg
mapTile selected g =
  box
    "map"
    [ button_ [class_ "start", onClick (Play (playMap g.file))] [img_ [src_ g.picture], h2_ [] [text (ms g.mapLevel.levelName)], difficultyRow g]
    , button (if isOpen then "info picked" else "info") (open (Maps (if isOpen then Nothing else Just g.file))) "Details"
    ]
  where
    isOpen = selected == Just g.file

-- | The file name of the map whose details are open.
details :: Model -> Maybe MisoString
details m = case m.page of
  Maps selected -> selected
  _other -> Nothing

mapDetails :: Maybe GameMap -> View c () m Msg
mapDetails selected =
  box "details" $
    concat
      [ [ h2_ [] [text (ms g.mapLevel.levelName)]
        , difficultyRow g
        , line (ms g.mapLevel.description)
        ]
          ++ [line ("Best time: " <> ms (clock (minimum runs))) | Just runs <- [nonEmpty g.runs]]
          ++ [box "past" [text ("Past runs: " <> Miso.String.intercalate ", " (map (ms . clock) g.runs))] | not (null g.runs)]
      | Just g <- [selected]
      ]

difficultyRow :: GameMap -> View c () m Msg
difficultyRow g =
  box "difficulty" $
    span_ [] [text (maybe "" (ms . difficultyName) g.mapLevel.difficulty)]
      : [span_ [class_ "completed"] [text "✓ Completed"] | not (null g.runs)]

-- | The settings: another page of the menu.
settings :: Put c -> Page -> View c () m Msg
settings put page =
  panel "panel" "Settings" $
    [ put "options" (\Model{options = o} -> (o.sensitivity, o.volume, map (`isOn` o) switches)) optionRows
    , put "schemes" (\m -> (m.options.scheme, m.options.ownSchemes)) schemeRows
    , put "keys" (.options.bindings) keyRows
    , box "foot" $
        if page == ConfirmReset
          then -- Cancel is where Reset was, so that a double click resets nothing.
            [ span_ [] [text "Reset all settings and keys?"]
            , button "danger" (Change resetSettings) "Yes, reset"
            , button "" (open Settings) "Cancel"
            ]
          else [button "reset" (open ConfirmReset) "Reset"]
    ]
      ++ [ -- Over the whole menu, so that a mouse button being bound clicks nothing.
         box
           "capture"
           [ line ("Press a key or mouse button for \"" <> name <> "\".")
           , line "Hold several to bind them together. Esc cancels."
           ]
         | Rebinding c <- [page]
         , Just name <- [lookup c commandNames]
         ]

row :: MisoString -> [View c () m Msg] -> View c () m Msg
row name controls = box "row" [span_ [] [text name], box "controls" controls]

optionRows :: (Double, Double, [Bool]) -> View c () m Msg
optionRows (sensitivity, volume, areOn) =
  div_ [] $
    [ row "Look sensitivity" [slider (0.5, 6) 0.1 sensitivity (\x o -> o{sensitivity = x}), span_ [] [text (ms sensitivity)]]
    , row "Volume" [slider (0, 100) 5 volume (\x o -> o{volume = x})]
    ]
      ++ [row s.label [checkbox on (setOption . s.turn)] | (s, on) <- zip switches areOn]
  where
    checkbox on set = input_ [type_ "checkbox", checked_ on, onChecked (\(Miso.Checked new) -> set new)]

schemeRows :: (String, [(String, Scheme)]) -> View c () m Msg
schemeRows (chosen, own) =
  div_ [] $
    row
      "Colorscheme"
      ( [button (if name == chosen then "picked" else "pick") (setSchemes name own) (ms name) | (name, _) <- builtIn ++ own]
          ++ [button "add" (setOption (\o -> o{scheme = newName, ownSchemes = own ++ [(newName, schemeOf o)]})) "+"]
      )
      : [ row (ms chosen) $
            [Html.label_ [] [input_ [type_ "color", value_ (ms (toHex (colourOf scheme role))), onChange (recolour role)], text (ms label)] | (role, label) <- roles]
              ++ [button "reset" (setSchemes defaultScheme (filter ((/= chosen) . fst) own)) "Delete"]
        | Just scheme <- [lookup chosen own]
        ]
  where
    setSchemes scheme ownSchemes = setOption (\o -> o{scheme, ownSchemes})
    newName = fromMaybe "Custom" (find (`notElem` map fst own) ["Custom " <> show i | i <- [1 .. length own + 1]])
    recolour role hex = setSchemes chosen [(name, if name == chosen then [(r, if r == role then colour else c) | (r, c) <- s] else s) | (name, s) <- own]
      where
        colour = fromMaybe 0 (readMaybe ("0x" <> drop 1 (fromMisoString hex)))

keyRows :: Bindings -> View c () m Msg
keyRows bindings =
  box "keys" $
    box "head" [h2_ [] [text "Keys"], span_ [class_ "note"] [text "Click a key to remove it"]]
      : [row name (map (key c) (chordsOf c bindings) ++ [add c]) | (c, name) <- commandNames]
      ++ [p_ [] [text "Orange keys do more than one thing."] | any (isShared bindings . snd) bindings]
  where
    key c chord =
      button (if isShared bindings chord then "key shared" else "key") (setOption (\o -> o{bindings = delete (c, chord) o.bindings})) (ms (chordName chord))
    add c = button "add" (open (Rebinding c)) "+"

-- | What the settings call each command, in order.
commandNames :: [(Command, MisoString)]
commandNames =
  [ (Act Forward, "Forward")
  , (Act StrafeLeft, "Left")
  , (Act Back, "Back")
  , (Act StrafeRight, "Right")
  , (Act GA, "GA")
  , (Act Jump, "Jump")
  , (Act Crouch, "Crouch")
  , (Act Beam, "Beam")
  , (BackToCheckpoint, "Last checkpoint")
  , (RestartRun, "Restart run")
  ]

-- | A number of the GA curve that the tuning panel changes, and its name in "Mparkour.Config".
data Knob = Knob
  { constant :: MisoString
  , label :: MisoString
  , range :: (Double, Double)
  , increment :: Double
  , value :: GaCurve -> Double
  , change :: Double -> GaCurve -> GaCurve
  }

knobs :: [Knob]
knobs =
  [ Knob "gaSpeed" "Flight speed (m/s)" (8, 40) 0.5 (.gcSpeed) (\v c -> c{gcSpeed = v})
  , Knob "gaAccel" "Turn acceleration (m/s²)" (20, 1000) 5 (.gcAccel) (\v c -> c{gcAccel = v})
  , Knob "gaEase" "Ease-out rate (1/s)" (0.5, 8) 0.05 (.gcEase) (\v c -> c{gcEase = v})
  , Knob "gaRelease" "Release below speed (m/s)" (0, 15) 0.1 (.gcRelease) (\v c -> c{gcRelease = v})
  ]

-- | The GA curve tuning panel, with the values as Haskell to paste into "Mparkour.Config".
tuning :: GaCurve -> View c () m Msg
tuning curve =
  details_
    [class_ "tuning"]
    [ summary_ [] [text "GA curve tuning"]
    , box "settings" $
        concat
          [ [ Html.label_ [] [text (k.label <> ": " <> ms (k.value curve))]
            , slider k.range k.increment (k.value curve) (\x o -> o{curve = k.change x o.curve})
            ]
          | k <- knobs
          ]
    , button "" (setOption (\o -> o{curve = defaultGaCurve})) "Reset"
    , pre_ [] [text (Miso.String.unlines [k.constant <> " = " <> ms (k.value curve) | k <- knobs])]
    ]

-- | A slider over a range in steps, with its value now and what it sets.
slider :: (Double, Double) -> Double -> Double -> (Double -> Options -> Options) -> View c () m Msg
slider (lo, hi) increment value set =
  input_ [type_ "range", min_ (ms lo), max_ (ms hi), step_ (ms increment), value_ (ms value), onInput (setOption . set . fromMisoString)]
