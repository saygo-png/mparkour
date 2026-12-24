{-# LANGUAGE OverloadedStrings #-}

-- | The page around the canvas: the HUD, the menu with its settings, and the touch buttons.
module View (
  Screen (..),
  screenOf,
  Msg (..),
  viewHud,
  showLive,
) where

import Data.List (delete, find, (!?))
import Data.List.NonEmpty (nonEmpty)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import FrameStats qualified
import Miso (View, text)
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
import Storage (Options (..), defaultOptions, same, schemeOf)
import Text.Read (readMaybe)
import Web qualified

-- | The game as the page shows it: equal while the page looks the same, apart from
-- what 'showLive' keeps up to date. Miso builds the whole page again when this
-- changes, which takes longer than the rest of a frame. The maps' runs aren't compared: they
-- change together with 'finishedAt'.
data Screen = Screen
  { game :: Model
  , ready :: Bool
  -- ^ GA would start now.
  }

screenOf :: Model -> Screen
screenOf game = Screen{game, ready = canGa (levelOf game) game.cur}

instance Eq Screen where
  a == b = a.game.options `same` b.game.options && a.ready == b.ready && shown a.game == shown b.game
    where
      shown m =
        ( (m.playing, m.started, m.page, m.course, m.mapError, m.frames)
        , (m.lastScore, m.bestScore)
        , (m.cur.checkpoint, m.cur.deaths, m.cur.gaLeft, (\n -> (n.orbsHave, n.orbsNeed)) <$> m.cur.orbNotice, m.cur.finishedAt)
        )

data Msg
  = -- | The game changed: show it.
    Show Model
  | -- | Starts or resumes playing, after a change.
    Play (Model -> Model)
  | Change (Model -> Model)

open :: Page -> Msg
open page = Change (\m -> m{page})

setOption :: (Options -> Options) -> Msg
setOption f = Change (\m -> m{options = f m.options})

-- | Everything on the settings page back to its default, but for the player's own schemes.
resetSettings :: Model -> Model
resetSettings m = m{page = Settings, options = (defaultOptions m.phone){curve = m.options.curve, ownSchemes = m.options.ownSchemes}}

-- | All of the page but the canvas.
viewHud :: Screen -> [View () () Screen Msg]
viewHud s = hud s ++ [touchButtons | m.phone, m.playing] ++ [page | not m.playing]
  where
    m = s.game
    page = case m.page of
      MainMenu -> menu m
      Maps selected -> mapSelection selected m
      _settings -> settings m

-- | Shows what changes in almost every frame, without miso: 'hud' leaves these empty.
showLive :: Model -> IO ()
showLive m = Web.showNumbers (ms (clock (runSeconds p))) (round m.fps) (isJust p.ga) (p.cooldown > 0) (round (100 * clamp01 gaFill))
  where
    -- The GA meter: charge while flying, else the cooldown. Empty with no GA left.
    p = m.cur
    gaFill = maybe (if hasUse p then 1 - p.cooldown / gaCooldown else 0) (chargeOf . (.gaTime)) p.ga

-- | Only for touch screens. "Input" reads the commands from the ids.
touchButtons :: View () () Screen Msg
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

hud :: Screen -> [View () () Screen Msg]
hud Screen{game = m, ready} =
  [ div_ [class_ ("crosshair" <> if ready then " ready" else "")] []
  , div_
      [class_ "status"]
      -- Both modes have the time second: miso keeps the element, with the text of 'showLive'.
      ( ( if isJust m.infinite
            then [div_ [class_ "score"] [text (ms p.checkpoint)], div_ [id_ "time"] [], div_ [] [text ("Best " <> ms m.bestScore)]]
            else
              [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length m.course.level.checkpoints))]
              , div_ [id_ "time"] []
              , div_ [] [text ("Deaths " <> ms p.deaths)]
              ]
        )
          ++ [div_ [id_ "fps"] []]
          ++ [FrameStats.view m.frames | m.options.showFrames]
      )
  , div_ [id_ "gameter"] [div_ [id_ "gafill"] []]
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

menu :: Model -> View () () Screen Msg
menu m =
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
    , p_ [] [text ("Best infinite run: " <> ms (checkpointCount m.bestScore) <> ".") | m.bestScore > 0]
    , tuning m
    ]

-- | The maps to choose from, and beside them the details of one: another page of the menu.
mapSelection :: Maybe MisoString -> Model -> View () () Screen Msg
mapSelection selected m =
  div_
    [class_ "menu"]
    [ div_
        [class_ "panel wide"]
        [ div_ [class_ "head"] [h1_ [] [text "Maps"], button_ [class_ "back", onClick (open MainMenu)] [text "Back"]]
        , div_ [class_ "selection"] (div_ [class_ "maps"] (map tile (mapsInOrder m)) : [details g | Just g <- [(`Map.lookup` m.maps) =<< selected]])
        ]
    ]
  where
    tile g =
      div_
        [class_ "map"]
        [ button_ [class_ "start", onClick (Play (playMap g))] [img_ [src_ g.picture], h2_ [] [text (ms g.mapLevel.levelName)], difficulty g]
        , button_
            [class_ (if selected == Just g.file then "info picked" else "info"), onClick (open (Maps (if selected == Just g.file then Nothing else Just g.file)))]
            [text "Details"]
        ]
    details g =
      div_
        [class_ "details"]
        ( [ h2_ [] [text (ms g.mapLevel.levelName)]
          , difficulty g
          , div_ [] [text (ms g.mapLevel.description)]
          ]
            ++ [div_ [] [text ("Best time: " <> ms (clock (minimum runs)))] | Just runs <- [nonEmpty g.runs]]
            ++ [div_ [class_ "past"] [text ("Past runs: " <> Miso.String.intercalate ", " (map (ms . clock) g.runs))] | not (null g.runs)]
        )
    difficulty g =
      div_ [class_ "difficulty"] $
        span_ [] [text (maybe "" (ms . difficultyName) g.mapLevel.difficulty)]
          : [span_ [class_ "completed"] [text "✓ Completed"] | not (null g.runs)]

-- | The settings: another page of the menu.
settings :: Model -> View () () Screen Msg
settings m =
  div_
    [class_ "menu"]
    ( div_
        [class_ "panel"]
        ( [ div_ [class_ "head"] [h1_ [] [text "Settings"], button_ [class_ "back", onClick (open MainMenu)] [text "Back"]]
          , row
              "Look sensitivity"
              [ slider 0.5 6 0.1 m.options.sensitivity (\x o -> o{sensitivity = x})
              , span_ [] [text (ms m.options.sensitivity)]
              ]
          , row "Volume" [slider 0 100 5 m.options.volume (\x o -> o{volume = x})]
          , row "Show frame timing" [checkbox m.options.showFrames (\on o -> o{showFrames = on})]
          , row "Toggle GA" [checkbox m.options.toggleGa (\on o -> o{toggleGa = on})]
          , row "Noise effects" [checkbox m.options.noise (\on o -> o{noise = on})]
          , row "Rain" [checkbox m.options.rain (\on o -> o{rain = on})]
          , row "Colorscheme" $
              [button_ [class_ (if name == chosen then "picked" else "pick"), onClick (setSchemes name own)] [text (ms name)] | (name, _) <- builtIn ++ own]
                ++ [button_ [class_ "add", onClick (setSchemes newName (own ++ [(newName, schemeOf m.options)]))] [text "+"]]
          ]
            ++ [ row (ms chosen) $
                   [Html.label_ [] [input_ [type_ "color", value_ (ms (toHex (colourOf scheme role))), onChange (recolour role)], text (ms label)] | (role, label) <- roles]
                     ++ [button_ [class_ "reset", onClick (setSchemes defaultScheme (filter ((/= chosen) . fst) own))] [text "Delete"]]
               | Just scheme <- [lookup chosen own]
               ]
            ++ [div_ [class_ "head"] [h2_ [] [text "Keys"], span_ [class_ "note"] [text "Click a key to remove it"]]]
            ++ [row name (map (key c) (chordsOf c m.options.bindings) ++ [add c]) | (c, name) <- commandNames]
            ++ [p_ [] [text "Orange keys do more than one thing."] | any (isShared m.options.bindings . snd) m.options.bindings]
            ++ [ div_ [class_ "foot"] $
                   if m.page == ConfirmReset
                     then -- Cancel is where Reset was, so that a double click resets nothing.
                       [ span_ [] [text "Reset all settings and keys?"]
                       , button_ [class_ "danger", onClick (Change resetSettings)] [text "Yes, reset"]
                       , button_ [onClick (open Settings)] [text "Cancel"]
                       ]
                     else [button_ [class_ "reset", onClick (open ConfirmReset)] [text "Reset"]]
               ]
        )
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
  where
    row name controls = div_ [class_ "row"] [span_ [] [text name], div_ [class_ "controls"] controls]
    checkbox on set = input_ [type_ "checkbox", checked_ on, onChecked (\(Miso.Checked new) -> setOption (set new))]
    setSchemes scheme ownSchemes = setOption (\o -> o{scheme, ownSchemes})
    own = m.options.ownSchemes
    chosen = m.options.scheme
    newName = fromMaybe "Custom" (find (`notElem` map fst own) ["Custom " <> show i | i <- [1 .. length own + 1]])
    recolour role hex = setSchemes chosen [(name, if name == chosen then [(r, if r == role then colour else c) | (r, c) <- s] else s) | (name, s) <- own]
      where
        colour = fromMaybe 0 (readMaybe ("0x" <> drop 1 (fromMisoString hex)))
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
tuning :: Model -> View () () Screen Msg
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
slider :: Double -> Double -> Double -> Double -> (Double -> Options -> Options) -> View () () Screen Msg
slider lo hi increment value set =
  input_ [type_ "range", min_ (ms lo), max_ (ms hi), step_ (ms increment), value_ (ms value), onInput (setOption . set . fromMisoString)]
