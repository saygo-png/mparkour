{-# LANGUAGE OverloadedStrings #-}

-- | The page around the canvas: the HUD, the menu with its settings, and the touch buttons.
module View (
  Part (..),
  Screen (..),
  screenOf,
  Msg (..),
  viewPart,
) where

import Data.List (delete, find, (!?))
import Data.List.NonEmpty (nonEmpty)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import FrameStats qualified
import Input (Raw)
import Miso (DOMRef, View, text)
import Miso qualified
import Miso.CSS qualified as CSS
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
import Storage (Options (..), defaultOptions, same, schemeOf)
import Text.Read (readMaybe)

-- | The parts of the page. Miso builds a part again when what it shows changes, and only
-- that part: building all of the page takes longer than a frame. They are shown in this
-- order, one in a frame, so the menu's pages come first.
data Part
  = -- | Everything, with the other parts in it.
    WholePage
  | MapDetails
  | SettingsPage
  | OptionRows
  | SchemeRows
  | KeyRows
  | Menu
  | Tuning
  | BestRun
  | MapGrid
  | -- | The canvas.
    Backdrop
  | Hud
  | -- | What changes in almost every frame.
    Live
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The game as a part of the page shows it: equal while the part looks the same.
data Screen = Screen
  { part :: Part
  , game :: Model
  , ready :: Bool
  -- ^ GA would start now.
  }

screenOf :: Part -> Model -> Screen
screenOf part game = Screen{part, game, ready = canGa (levelOf game) game.cur}

-- | Compares everything of the game that 'viewPart' uses.
instance Eq Screen where
  a == b = case a.part of
    WholePage -> by (\m -> (m.playing, shownPage m))
    MapDetails -> by details && by (.maps)
    SettingsPage -> by (.page)
    OptionRows -> by (\m -> (m.options.sensitivity, m.options.volume)) && by (\m -> (m.options.showFrames, m.options.toggleGa, m.options.noise, m.options.rain))
    SchemeRows -> by (.options.scheme) && by (.options.ownSchemes)
    KeyRows -> by (.options.bindings)
    Menu -> by (\m -> (m.started, isNothing m.infinite, m.options.toggleGa)) && by (.options.bindings)
    Tuning -> by (.options.curve)
    BestRun -> by (.bestScore)
    MapGrid -> by details && by (.maps)
    Backdrop -> by (.options.scheme) && by (.options.ownSchemes)
    Hud ->
      a.ready == b.ready
        && by (\m -> (m.playing, m.course, m.mapError, m.lastScore, m.bestScore))
        && by (\m -> (m.cur.checkpoint, m.cur.deaths, m.cur.gaLeft, (\n -> (n.orbsHave, n.orbsNeed)) <$> m.cur.orbNotice, m.cur.finishedAt))
        && by (.options.bindings)
    -- Still while the game is paused, so that the page is free to answer the menu.
    Live -> by (\m -> if m.playing then Just (m.simTick, round m.fps :: Int, m.frames) else Nothing) && by (\m -> (m.simTick, m.course)) && by (.options.showFrames)
    where
      by :: (Eq a) => (Model -> a) -> Bool
      by f = f a.game `same` f b.game

data Msg
  = -- | A part of the page is there.
    Mounted
  | -- | The game changed: this part of the page may have to.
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

-- | The page of the menu that is open, without its details, if any.
shownPage :: Model -> Maybe Part
shownPage m = case m.page of
  _ | m.playing -> Nothing
  Starting -> Nothing
  MainMenu -> Just Menu
  Maps _ -> Just MapGrid
  _settings -> Just SettingsPage

-- | A part of the page, but for the canvas. Takes how to put another part in it.
viewPart :: (Part -> View c () Screen Msg) -> Screen -> View c () Screen Msg
viewPart put s = case s.part of
  WholePage -> div_ [class_ "game"] (put Backdrop : put Hud : [div_ [hidden_ (shownPage m /= Just page)] [content] | (page, content) <- pages])
  MapDetails -> mapDetails m
  SettingsPage -> settings put m
  OptionRows -> optionRows m
  SchemeRows -> schemeRows m
  KeyRows -> keyRows m
  Menu -> menu put m
  Tuning -> tuning m
  BestRun -> p_ [] [text ("Best infinite run: " <> ms (checkpointCount m.bestScore) <> ".") | m.bestScore > 0]
  MapGrid -> div_ [class_ "maps"] (map (mapTile m) (mapsInOrder m))
  Backdrop -> div_ [] []
  Hud -> div_ [class_ "hud"] (hud put s ++ [touchButtons | m.phone, m.playing])
  Live -> live m
  where
    m = s.game
    -- They stay on the page, hidden: opening one only has to show it.
    pages = [(Menu, put Menu), (MapGrid, mapSelection put), (SettingsPage, put SettingsPage)]

-- | The time, the frames per second, and the GA meter.
live :: Model -> View c () Screen Msg
live m =
  div_
    [class_ "live"]
    ( [ div_ [id_ "time"] [text (ms (clock (runSeconds p)))]
      , div_ [id_ "fps"] [text (ms (round m.fps :: Int) <> " fps")]
      , div_
          [id_ "gameter", class_ (if isJust p.ga then "charge" else if p.cooldown > 0 then "cooldown" else "ready")]
          [div_ [id_ "gafill", CSS.style_ [CSS.height (ms (round (100 * clamp01 gaFill) :: Int) <> "%")]] []]
      ]
        ++ [FrameStats.view m.frames | m.options.showFrames]
    )
  where
    -- The GA meter: charge while flying, else the cooldown. Empty with no GA left.
    p = m.cur
    gaFill = maybe (if hasUse p then 1 - p.cooldown / gaCooldown else 0) (chargeOf . (.gaTime)) p.ga

-- | Only for touch screens. "Input" reads the commands from the ids.
touchButtons :: View c () Screen Msg
touchButtons =
  div_
    [class_ "touch"]
    ( button_ [id_ "pause", onClick (open Settings)] [text "☰"]
        : [ button_ [id_ name] [text label]
          | (name, label) <-
              [("joystick", "Move"), (command BackToCheckpoint, "Reset"), (command (Act Beam), "Beam"), (command (Act Crouch), "Crouch")]
                ++ [(command (Act GA), "GA"), (command (Act Jump), "Jump")]
          ]
    )
  where
    command = ms . show

hud :: (Part -> View c () Screen Msg) -> Screen -> [View c () Screen Msg]
hud put Screen{game = m, ready} =
  [ div_ [class_ ("crosshair" <> if ready then " ready" else "")] []
  , div_
      [class_ "status"]
      ( put Live
          : if isJust m.infinite
            then [div_ [class_ "score"] [text (ms p.checkpoint)], div_ [class_ "last"] [text ("Best " <> ms m.bestScore)]]
            else
              [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length m.course.level.checkpoints))]
              , div_ [class_ "last"] [text ("Deaths " <> ms p.deaths)]
              ]
      )
  ]
    ++ [div_ [class_ "gaunlimited"] [text "∞"] | p.gaLeft == Unlimited]
    ++ [div_ [class_ "hint"] [text (ms hintText)] | m.playing, not (null hintText)]
    ++ [ div_ [class_ "orbnotice"] [text ("Pick up the " <> (if n.orbsNeed == 1 then "orb" else "orbs") <> ". " <> ms n.orbsHave <> "/" <> ms n.orbsNeed)]
       | Just n <- [p.orbNotice]
       ]
    ++ [div_ [class_ "maperror"] [text ("The map didn't load: " <> e)] | Just e <- [m.mapError]]
    ++ [div_ [class_ "hint"] [text ("Finished in " <> ms (clock (runSeconds p)) <> ". Free mode: the ground is safe and GA is unlimited. " <> keysFor RestartRun m <> " to run again")] | m.playing, isJust p.finishedAt]
  where
    p = m.cur
    hintText
      | isJust m.infinite, p.checkpoint > 0 = ""
      | isJust m.infinite = maybe "" (\n -> "You reached " <> checkpointCount n <> ". ") m.lastScore <> "How far can you get? One reset ends the run."
      | otherwise = levelHint
    levelHint = unwords (map onKeys (words (maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint))))
    -- Hints name the default keys.
    onKeys = \case
      "Shift" -> shortNames (Act GA) m.options.bindings
      "Space" -> shortNames (Act Jump) m.options.bindings
      w -> w

checkpointCount :: Int -> String
checkpointCount n = show n <> (if n == 1 then " checkpoint" else " checkpoints")

-- | A command's keys, for text.
keysFor :: Command -> Model -> MisoString
keysFor c m = ms (shortNames c m.options.bindings)

clock :: Double -> String
clock s = show minutes <> ":" <> twoDigits seconds <> "." <> twoDigits hundredths
  where
    -- In whole numbers: printf and divMod' of a Double are slow, and this runs every frame.
    (wholeSeconds, hundredths) = (round (100 * s) :: Int) `quotRem` 100
    (minutes, seconds) = wholeSeconds `quotRem` 60
    twoDigits n = [c | n < 10, c <- "0"] <> show n

menu :: (Part -> View c () Screen Msg) -> Model -> View c () Screen Msg
menu put m =
  div_
    [class_ "menu"]
    [ h1_ [] [text "mparkour"]
    , p_ [] [text "Reach every checkpoint. Touching the ground outside a checkpoint will reset you."]
    , div_ [class_ "buttons"] $
        [button_ [class_ "play", onClick (if m.started then Play id else open (Maps Nothing))] [text (if m.started then "Resume" else "Play")]]
          ++ [button_ [onClick (open (Maps Nothing))] [text "Maps"] | m.started]
          ++ [button_ [onClick (Play startInfinite)] [text "Infinite mode"] | isNothing m.infinite]
          ++ [button_ [onClick (open Settings)] [text "Settings"]]
    , div_
        [class_ "controls"]
        [ table_
            []
            [ tr_ [] [td_ [] [text k], td_ [] [text v]]
            | (k, v) <-
                [ ("Mouse", "Look")
                , (Miso.String.unwords (map ((`keysFor` m) . Act) [Forward, StrafeLeft, Back, StrafeRight]), "Move")
                , (keysFor (Act GA) m <> (if m.options.toggleGa then "" else " (hold)"), "fly to the crystal. This is called GA")
                , (keysFor (Act Jump) m, "Jump. Hold in the air to glide. in GA: slingshot where you are looking. ")
                , (keysFor (Act Crouch) m, "Crouch. in GA: superjump")
                , (keysFor (Act Beam) m, "Beam the crystal to keep it targeted without sight for 1.5s")
                , (keysFor BackToCheckpoint m, "Reset to the last checkpoint")
                , (keysFor RestartRun m, "Restart the whole run")
                , ("Esc", "Pause")
                ]
            ]
        ]
    , put BestRun
    , put Tuning
    ]

-- | The maps to choose from, and beside them the details of one: another page of the menu.
mapSelection :: (Part -> View c () Screen Msg) -> View c () Screen Msg
mapSelection put =
  div_
    [class_ "menu"]
    [ div_
        [class_ "panel wide"]
        [ div_ [class_ "head"] [h1_ [] [text "Maps"], button_ [class_ "back", onClick (open MainMenu)] [text "Back"]]
        , div_ [class_ "selection"] [put MapGrid, put MapDetails]
        ]
    ]

mapTile :: Model -> GameMap -> View c () Screen Msg
mapTile m g =
  div_
    [class_ "map"]
    [ button_ [class_ "start", onClick (Play (playMap g))] [img_ [src_ g.picture], h2_ [] [text (ms g.mapLevel.levelName)], difficultyRow g]
    , button_ [class_ (if isOpen then "info picked" else "info"), onClick (open (Maps (if isOpen then Nothing else Just g.file)))] [text "Details"]
    ]
  where
    isOpen = details m == Just g.file

-- | The file name of the map whose details are open.
details :: Model -> Maybe MisoString
details m = case m.page of
  Maps selected -> selected
  _other -> Nothing

mapDetails :: Model -> View c () Screen Msg
mapDetails m =
  div_ [class_ "details"] $
    concat
      [ [ h2_ [] [text (ms g.mapLevel.levelName)]
        , difficultyRow g
        , div_ [] [text (ms g.mapLevel.description)]
        ]
          ++ [div_ [] [text ("Best time: " <> ms (clock (minimum runs)))] | Just runs <- [nonEmpty g.runs]]
          ++ [div_ [class_ "past"] [text ("Past runs: " <> Miso.String.intercalate ", " (map (ms . clock) g.runs))] | not (null g.runs)]
      | Just g <- [(`Map.lookup` m.maps) =<< details m]
      ]

difficultyRow :: GameMap -> View c () Screen Msg
difficultyRow g =
  div_ [class_ "difficulty"] $
    span_ [] [text (maybe "" (ms . difficultyName) g.mapLevel.difficulty)]
      : [span_ [class_ "completed"] [text "✓ Completed"] | not (null g.runs)]

-- | The settings: another page of the menu.
settings :: (Part -> View c () Screen Msg) -> Model -> View c () Screen Msg
settings put m =
  div_
    [class_ "menu"]
    ( div_
        [class_ "panel"]
        [ div_ [class_ "head"] [h1_ [] [text "Settings"], button_ [class_ "back", onClick (open MainMenu)] [text "Back"]]
        , put OptionRows
        , put SchemeRows
        , put KeyRows
        , div_ [class_ "foot"] $
            if m.page == ConfirmReset
              then -- Cancel is where Reset was, so that a double click resets nothing.
                [ span_ [] [text "Reset all settings and keys?"]
                , button_ [class_ "danger", onClick (Change resetSettings)] [text "Yes, reset"]
                , button_ [onClick (open Settings)] [text "Cancel"]
                ]
              else [button_ [class_ "reset", onClick (open ConfirmReset)] [text "Reset"]]
        ]
        : [ -- Over the whole menu, so that a mouse button being bound clicks nothing.
          div_
            [class_ "capture"]
            [ div_ [] [text ("Press a key or mouse button for \"" <> name <> "\".")]
            , div_ [] [text "Hold several to bind them together. Esc cancels."]
            ]
          | Rebinding c <- [m.page]
          , Just name <- [lookup c commandNames]
          ]
    )

row :: MisoString -> [View c () Screen Msg] -> View c () Screen Msg
row name controls = div_ [class_ "row"] [span_ [] [text name], div_ [class_ "controls"] controls]

optionRows :: Model -> View c () Screen Msg
optionRows m =
  div_
    []
    [ row
        "Look sensitivity"
        [ slider 0.5 6 0.1 m.options.sensitivity (\x o -> o{sensitivity = x})
        , span_ [] [text (ms m.options.sensitivity)]
        ]
    , row "Volume" [slider 0 100 5 m.options.volume (\x o -> o{volume = x})]
    , row "Show frame timing" [checkbox m.options.showFrames (\on o -> o{showFrames = on})]
    , row "Toggle GA" [checkbox m.options.toggleGa (\on o -> o{toggleGa = on})]
    , row "Noise effects" [checkbox m.options.noise (\on o -> o{noise = on})]
    , row "Rain" [checkbox m.options.rain (\on o -> o{rain = on})]
    ]
  where
    checkbox on set = input_ [type_ "checkbox", checked_ on, onChecked (\(Miso.Checked new) -> setOption (set new))]

schemeRows :: Model -> View c () Screen Msg
schemeRows m =
  div_ [] $
    row
      "Colorscheme"
      ( [button_ [class_ (if name == chosen then "picked" else "pick"), onClick (setSchemes name own)] [text (ms name)] | (name, _) <- builtIn ++ own]
          ++ [button_ [class_ "add", onClick (setSchemes newName (own ++ [(newName, schemeOf m.options)]))] [text "+"]]
      )
      : [ row (ms chosen) $
            [Html.label_ [] [input_ [type_ "color", value_ (ms (toHex (colourOf scheme role))), onChange (recolour role)], text (ms label)] | (role, label) <- roles]
              ++ [button_ [class_ "reset", onClick (setSchemes defaultScheme (filter ((/= chosen) . fst) own))] [text "Delete"]]
        | Just scheme <- [lookup chosen own]
        ]
  where
    setSchemes scheme ownSchemes = setOption (\o -> o{scheme, ownSchemes})
    own = m.options.ownSchemes
    chosen = m.options.scheme
    newName = fromMaybe "Custom" (find (`notElem` map fst own) ["Custom " <> show i | i <- [1 .. length own + 1]])
    recolour role hex = setSchemes chosen [(name, if name == chosen then [(r, if r == role then colour else c) | (r, c) <- s] else s) | (name, s) <- own]
      where
        colour = fromMaybe 0 (readMaybe ("0x" <> drop 1 (fromMisoString hex)))

keyRows :: Model -> View c () Screen Msg
keyRows m =
  div_ [class_ "keys"] $
    div_ [class_ "head"] [h2_ [] [text "Keys"], span_ [class_ "note"] [text "Click a key to remove it"]]
      : [row name (map (key c) (chordsOf c m.options.bindings) ++ [add c]) | (c, name) <- commandNames]
      ++ [p_ [] [text "Orange keys do more than one thing."] | any (isShared m.options.bindings . snd) m.options.bindings]
  where
    key c chord =
      button_
        [class_ (if isShared m.options.bindings chord then "key shared" else "key"), onClick (setOption (\o -> o{bindings = delete (c, chord) o.bindings}))]
        [text (ms (chordName chord))]
    add c = button_ [class_ "add", onClick (open (Rebinding c))] [text "+"]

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

data Knob = Knob {knobLabel :: MisoString, lo :: Double, hi :: Double, stepBy :: Double, knobGet :: GaCurve -> Double, knobSet :: Double -> GaCurve -> GaCurve}

curveKnobs :: [(String, Knob)]
curveKnobs =
  [ ("gaSpeed", Knob "Flight speed (m/s)" 8 40 0.5 (.gcSpeed) (\v c -> c{gcSpeed = v}))
  , ("gaAccel", Knob "Turn acceleration (m/s²)" 20 1000 5 (.gcAccel) (\v c -> c{gcAccel = v}))
  , ("gaEase", Knob "Ease-out rate (1/s)" 0.5 8 0.05 (.gcEase) (\v c -> c{gcEase = v}))
  , ("gaRelease", Knob "Release below speed (m/s)" 0 15 0.1 (.gcRelease) (\v c -> c{gcRelease = v}))
  ]

-- | The GA curve tuning panel, with the values as Haskell to paste into "Mparkour.Config".
tuning :: Model -> View c () Screen Msg
tuning m =
  details_
    [class_ "tuning"]
    [ summary_ [] [text "GA curve tuning"]
    , div_
        [class_ "settings"]
        ( concat
            [ [ Html.label_ [] [text (k.knobLabel <> ": " <> ms (show (k.knobGet m.options.curve)))]
              , slider k.lo k.hi k.stepBy (k.knobGet m.options.curve) (\x o -> o{curve = k.knobSet x o.curve})
              ]
            | (_, k) <- curveKnobs
            ]
        )
    , button_ [onClick (setOption (\o -> o{curve = defaultGaCurve}))] [text "Reset"]
    , pre_ [] [text (ms (unlines [name <> " = " <> show (k.knobGet m.options.curve) | (name, k) <- curveKnobs]))]
    ]

-- | A slider from a low to a high value in steps, with its value now and what it sets.
slider :: Double -> Double -> Double -> Double -> (Double -> Options -> Options) -> View c () Screen Msg
slider lo hi increment value set =
  input_ [type_ "range", min_ (ms lo), max_ (ms hi), step_ (ms increment), value_ (ms value), onInput (setOption . set . fromMisoString)]
