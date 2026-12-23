{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim.
--
-- The course is a TrenchBroom map: @maps/ground-run.map@, or @maps/NAME.map@
-- for @?map=NAME@. Under @nix run .#dev@ the map is reloaded when it changes.
--
-- Each frame runs the fixed-rate sim up to the frame's time and draws the
-- state interpolated between the last two ticks.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, when)
import Data.Char (isAlphaNum)
import Data.Fixed (divMod')
import Data.IORef
import Data.List (delete, partition, (!?))
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import FrameStats (FrameStats, noFrames)
import FrameStats qualified
import Input (Input, Raw (..), RawKind (..))
import Input qualified
import Miso (DOMRef, Effect, Phase (BUBBLE), Sub, View, component, defaultEvents, get, modify, rAFSub, startApp, sync, sync_, text)
import Miso qualified
import Miso.CSS qualified as CSS
import Miso.Canvas qualified as Canvas
import Miso.DSL (fromJSValUnchecked, jsg, setField, (!))
import Miso.Html.Element hiding (label_)
import Miso.Html.Element qualified as Html
import Miso.Html.Event
import Miso.Html.Property
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Mparkour.Bindings
import Mparkour.Config (gaCooldown, glideFallSpeed, tickDt, tickMs)
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Sim
import Render qualified
import Sound (Sound (..))
import Sound qualified
import Storage qualified
import Text.Printf (printf)
import Web qualified

data Model = Model
  { playing :: Bool
  , started :: Bool
  , prev :: PlayerState
  , cur :: PlayerState
  , simTick :: Int
  , simClock :: Double
  -- ^ Run time in ms; stops while paused.
  , pending :: [Event]
  , inputLog :: [Event]
  -- ^ The run's input log, newest first.
  , lastFrame :: Maybe Double
  , camYaw :: Double
  , camPitch :: Double
  , alpha :: Double
  , fps :: Double
  , frames :: FrameStats
  , showFrames :: Bool
  , noise :: Bool
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , sensitivity :: Double
  , bindings :: Bindings
  , page :: Page
  , best :: Maybe Double
  , mapName :: MisoString
  , sounds :: [Sound]
  , walked :: Double
  -- ^ Metres walked since the last footstep.
  , curve :: GaCurve
  , course :: Course
  , mapError :: Maybe MisoString
  -- ^ Why the latest map didn't load; the previous course stays.
  }
  deriving stock (Eq)

-- | What the menu shows.
data Page
  = MainMenu
  | Settings
  | -- | The settings, waiting for a new key for a command.
    Rebinding Command
  | -- | The settings, asking whether to reset them.
    ConfirmReset
  deriving stock (Eq)

-- | The course being played, numbered per load (levels can't be compared).
data Course = Course {number :: Int, level :: Level}

instance Eq Course where
  a == b = a.number == b.number

data Msg
  = Frame Double
  | Stepped Double [Raw] (Double, Double) Double
  | Play
  | SetSensitivity MisoString
  | SetCurve Knob MisoString
  | ResetCurve
  | Restart
  | ShowFrames Bool
  | SetNoise Bool
  | SetToggleGa Bool
  | Open Page
  | SetBindings Bindings
  | ResetSettings
  | MapChanged MisoString

initialModel :: Level -> MisoString -> Maybe Storage.Settings -> Bindings -> Maybe Double -> Bool -> Bool -> Bool -> Model
initialModel level name saved keys bestTime framesShown noise toggleGa =
  Model
    { playing = False
    , started = False
    , prev = p0
    , cur = p0
    , simTick = 0
    , simClock = 0
    , pending = []
    , inputLog = []
    , lastFrame = Nothing
    , camYaw = 0
    , camPitch = 0
    , alpha = 0
    , fps = 0
    , frames = noFrames
    , showFrames = framesShown
    , noise
    , toggleGa
    , sensitivity = maybe defaultSensitivity (.sensitivity) saved
    , bindings = keys
    , page = MainMenu
    , best = bestTime
    , mapName = name
    , sounds = []
    , walked = 0
    , curve = maybe defaultGaCurve (.curve) saved
    , course = Course 0 level
    , mapError = Nothing
    }
  where
    p0 = newPlayer level

defaultSensitivity :: Double
defaultSensitivity = 2.2

restart :: Model -> Model
restart m =
  m{prev = p, cur = p, simTick = 0, simClock = 0, pending = [], inputLog = []}
  where
    p = newPlayer m.course.level

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

updateModel :: Input -> Sound.Audio -> IORef Double -> Bool -> Msg -> Effect () () Model Msg
updateModel input audio drawMs phone = \case
  Frame t -> sync (Stepped t <$> Input.drain input t <*> Input.currentLook input <*> readIORef drawMs)
  Stepped t raws (y, p) draw -> do
    before <- get
    modify (\m -> stepFrame t raws m{camYaw = y, camPitch = p, sounds = [], frames = FrameStats.record t draw m.frames})
    m <- get
    when (m.bindings /= before.bindings) (change id)
    sync_ $ do
      forM_ m.best $ \b -> when (m.best /= before.best) (Storage.saveBest m.mapName b)
      mapM_ (Sound.play audio) m.sounds
      Sound.setGlide audio (m.playing && gliding m.cur)
  Play -> sync_ (Sound.resume audio >> Input.requestLock input)
  SetSensitivity s -> change (\m -> m{sensitivity = fromMisoString s})
  SetCurve k s -> change (\m -> m{curve = k.knobSet (fromMisoString s) m.curve})
  ResetCurve -> change (\m -> m{curve = defaultGaCurve})
  Restart -> modify restart
  ShowFrames on -> change (\m -> m{showFrames = on})
  SetNoise on -> change (\m -> m{noise = on})
  SetToggleGa on -> change (\m -> m{toggleGa = on})
  Open page -> modify (\m -> m{page}) >> sync_ (case page of Rebinding _ -> Input.captureKeys input; _other -> pure ())
  SetBindings bindings -> change (\m -> m{bindings})
  ResetSettings -> change (\m -> m{sensitivity = defaultSensitivity, showFrames = False, noise = True, toggleGa = phone, bindings = defaultBindings, page = Settings})
  MapChanged src -> modify $ \m -> case parseMap (fromMisoString src) of
    Left err -> m{mapError = Just (ms err)}
    Right level ->
      let m' = m{course = Course (m.course.number + 1) level, mapError = Nothing}
       in -- Keep going unless the checkpoint is gone.
          if m.cur.checkpoint < length level.checkpoints then m' else restart m'
  where
    -- Changes settings, and applies and remembers them.
    change f = do
      modify f
      m <- get
      sync_ $ do
        Input.setSensitivity input (m.sensitivity / 1000)
        Input.setBindings input m.bindings
        Storage.saveSettings (Storage.Settings m.sensitivity m.curve)
        Storage.saveFlag "frames" m.showFrames
        Storage.saveFlag "noise" m.noise
        Storage.saveFlag "toggle-ga" m.toggleGa
        Storage.saveBindings m.bindings

stepFrame :: Double -> [Raw] -> Model -> Model
stepFrame t raws m0 =
  runTicks
    m1
      { lastFrame = Just t
      , fps = if frameMs > 0 then 0.95 * m0.fps + 0.05 * (1000 / frameMs) else m0.fps
      }
  where
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = foldl' handle m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock} raws
    -- An event's time on the run clock; never in a tick that already ran.
    runTime m r = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))
    handle m r = case r.rawKind of
      LockChanged True -> m{playing = True, started = True, page = MainMenu}
      LockChanged False ->
        m{playing = False, pending = m.pending ++ [Event (runTime m r) r.rawYaw r.rawPitch (Release a) | a <- Set.toList m.cur.held]}
      Restarted -> restart m
      Captured chord -> m{page = Settings, bindings = case m.page of Rebinding c -> bind c chord m.bindings; _other -> m.bindings}
      RawEvent k
        | m.playing -> m{pending = m.pending ++ map (Event (runTime m r) r.rawYaw r.rawPitch) (if m.toggleGa then toggled k else [k])}
        | otherwise -> m
      where
        -- After a launch the sim still holds GA, so let go before pressing again.
        toggled = \case
          Release GA -> []
          Press GA -> Release GA : [Press GA | isNothing m.cur.ga, not m.cur.gaArmed]
          k -> [k]

runTicks :: Model -> Model
runTicks m0 = finish (go m0 (0 :: Int))
  where
    tickEnd m = fromIntegral (m.simTick + 1) * tickMs
    go m n
      | tickEnd m > m.simClock = m
      | n >= maxTicksPerFrame = m{simClock = fromIntegral m.simTick * tickMs}
      | otherwise =
          let (now, later) = partition ((< tickEnd m) . (.evTime)) m.pending
              next = tickPlayer (levelOf m) now m.cur
              (walked, steps) = walk m.walked next
           in go
                m
                  { prev = m.cur
                  , cur = next
                  , simTick = m.simTick + 1
                  , pending = later
                  , inputLog = reverse now ++ m.inputLog
                  , sounds = m.sounds ++ soundsOf m.cur next ++ steps
                  , walked
                  }
                (n + 1)
    finish m =
      let time = runSeconds m.cur
          justFinished = isNothing m.prev.finishedAt && isJust m.cur.finishedAt
       in m
            { alpha = clamp01 ((m.simClock - fromIntegral m.simTick * tickMs) / tickMs)
            , best =
                if justFinished
                  then Just (maybe time (min time) m.best)
                  else m.best
            }

levelOf :: Model -> Level
levelOf m = m.course.level{gaCurve = m.curve}

data Knob = Knob {knobLabel :: MisoString, lo :: Double, hi :: Double, stepBy :: Double, knobGet :: GaCurve -> Double, knobSet :: Double -> GaCurve -> GaCurve}

curveKnobs :: [(String, Knob)]
curveKnobs =
  [ ("gaSpeed", Knob "Flight speed (m/s)" 8 40 0.5 (.gcSpeed) (\v c -> c{gcSpeed = v}))
  , ("gaAccel", Knob "Turn acceleration (m/s²)" 20 1000 5 (.gcAccel) (\v c -> c{gcAccel = v}))
  , ("gaEase", Knob "Ease-out rate (1/s)" 0.5 8 0.05 (.gcEase) (\v c -> c{gcEase = v}))
  , ("gaRelease", Knob "Release below speed (m/s)" 0 15 0.1 (.gcRelease) (\v c -> c{gcRelease = v}))
  ]

soundsOf :: PlayerState -> PlayerState -> [Sound]
soundsOf before after
  | after.deaths > before.deaths = [Death]
  | otherwise =
      [Land (negate before.vel.y) | not before.grounded, after.grounded, before.vel.y < -1]
        ++ [GaStart | isNothing before.ga, isJust after.ga]
        ++ [OrbPickup | Set.size after.collected > Set.size before.collected]
        ++ [CheckpointReached | after.checkpoint > before.checkpoint]

-- | One tick of walking: the metres since the last footstep, and a footstep
-- when they make a stride. Standing still or leaving the ground leaves half a
-- stride, so that the first step comes soon after setting off.
walk :: Double -> PlayerState -> (Double, [Sound])
walk walked p
  | not p.grounded || isJust p.ga || speed < 0.5 = (stride / 2, [])
  | walked' < stride = (walked', [])
  | otherwise = (walked' - stride, [Footstep volume])
  where
    speed = norm (horizontal p.vel)
    walked' = walked + speed * tickDt
    (stride, volume) = if p.crouched then (1.5, 0.15) else (2, 0.3)

gliding :: PlayerState -> Bool
gliding p = Set.member Jump p.held && not p.grounded && isNothing p.ga && p.vel.y <= 1e-6 - glideFallSpeed

-- * View

viewModel :: IORef (Maybe Render.Scene3D) -> IORef Double -> Model -> View () () Model Msg
viewModel sceneRef drawMs m =
  div_
    [class_ "game"]
    ( Canvas.canvas_ [id_ "view"] initScene drawScene
        : hud m
        ++ [touchButtons | m.playing]
        ++ [if m.page == MainMenu then menu m else settings m | not m.playing]
    )
  where
    initScene :: DOMRef -> IO ()
    initScene dom = writeIORef sceneRef . Just =<< Render.setup dom
    drawScene :: () -> IO ()
    drawScene () = do
      start <- Web.performanceNow
      readIORef sceneRef >>= mapM_ (`Render.draw` frame m)
      writeIORef drawMs . subtract start =<< Web.performanceNow

frame :: Model -> Render.Frame
frame m =
  Render.Frame
    { level = m.course.level
    , levelNumber = m.course.number
    , -- Respawns jump; the rest is interpolated.
      eye = if norm (eyePos m.cur - eyePos m.prev) > 3 then eyePos m.cur else lerpV (eyePos m.prev) (eyePos m.cur) m.alpha
    , yaw = if m.playing then m.camYaw else m.cur.yaw
    , pitch = if m.playing then m.camPitch else m.cur.pitch
    , crystals = activeCrystals (levelOf m) m.cur
    , target = maybe (gaTarget (levelOf m) m.cur) (Just . (.gaGoal)) m.cur.ga
    , beamed = fst <$> m.cur.beam
    , checkpoint = m.cur.checkpoint
    , collected = m.cur.collected
    , sinceGa = (.gaTime) <$> m.cur.ga
    , gaReady = isNothing m.cur.ga && m.cur.cooldown <= 0 && hasUse m.cur
    , noise = m.noise
    }
  where
    lerpV a b t = a + t *^ (b - a)

-- | Shown on touch screens. "Input" reads the commands from the ids.
touchButtons :: View () () Model Msg
touchButtons =
  div_
    [class_ "touch"]
    ( button_ [id_ "pause", onClick (Open Settings)] [text "☰"]
        : [ button_ [id_ name] [text label]
          | (name, label) <-
              [("joystick", "Move"), (command BackToCheckpoint, "Reset"), (command (Act Beam), "Beam"), (command (Act Crouch), "Crouch")]
                ++ [(command (Act GA), "GA"), (command (Act Jump), "Jump")]
          ]
    )
  where
    command = ms . show

hud :: Model -> [View () () Model Msg]
hud m =
  [ div_ [class_ ("crosshair" <> if canGa (levelOf m) p then " ready" else "")] []
  , div_
      [class_ "status"]
      ( [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length m.course.level.checkpoints))]
        , div_ [] [text (ms (clock (runSeconds p)))]
        , div_ [] [text ("Deaths " <> ms p.deaths)]
        , div_ [] [text (ms (round m.fps :: Int) <> " fps")]
        ]
          ++ [FrameStats.view m.frames | m.showFrames]
      )
  , -- The GA meter: charge while flying, else the cooldown.
    div_
      [class_ ("gameter " <> if isJust p.ga then "charge" else if p.cooldown > 0 then "cooldown" else "ready")]
      [div_ [class_ "fill", CSS.style_ [CSS.height (ms (round (100 * clamp01 gaFill) :: Int) <> "%")]] []]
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
    gaFill = case p.ga of
      Just g -> g.gaCharge
      Nothing -> 1 - p.cooldown / gaCooldown
    hintText = unwords (map onKeys (words (maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint))))
    -- Hints name the default keys.
    onKeys = \case
      "Shift" -> shortNames (Act GA) m.bindings
      "Space" -> shortNames (Act Jump) m.bindings
      w -> w

-- | A command's keys, for text.
keysFor :: Command -> Model -> MisoString
keysFor c m = ms (shortNames c m.bindings)

clock :: Double -> String
clock s = printf "%d:%05.2f" minutes seconds
  where
    (minutes, seconds) = s `divMod'` 60 :: (Int, Double)

menu :: Model -> View () () Model Msg
menu m =
  div_
    [class_ "menu"]
    [ h1_ [] [text "mparkour"]
    , p_ [] [text "Reach every checkpoint. Touching the ground outside a checkpoint will reset you."]
    , button_ [class_ "play", onClick Play] [text (if m.started then "Resume" else "Play")]
    , button_ [onClick (Open Settings)] [text "Settings"]
    , div_
        [class_ "controls"]
        [ table_
            []
            [ tr_ [] [td_ [] [text k], td_ [] [text v]]
            | (k, v) <-
                [ ("Mouse", "Look")
                , (Miso.String.unwords (map ((`keysFor` m) . Act) [Forward, StrafeLeft, Back, StrafeRight]), "Move")
                , (keysFor (Act GA) m <> (if m.toggleGa then "" else " (hold)"), "fly to the crystal. This is called GA")
                , (keysFor (Act Jump) m, "Jump. Hold in the air to glide. in GA: slingshot where you are looking. ")
                , (keysFor (Act Crouch) m, "Crouch. in GA: superjump")
                , (keysFor (Act Beam) m, "Beam the crystal to keep it targeted without sight for 1.5s")
                , (keysFor BackToCheckpoint m, "Reset to the last checkpoint")
                , (keysFor RestartRun m, "Restart the whole run")
                , ("Esc", "Pause")
                ]
            ]
        ]
    , p_ [] [text (maybe "" (\b -> "Best: " <> ms (clock b)) m.best)]
    , tuning m
    ]

-- | The settings: another page of the menu.
settings :: Model -> View () () Model Msg
settings m =
  div_
    [class_ "menu"]
    ( div_
        [class_ "panel"]
        ( [ div_ [class_ "head"] [h1_ [] [text "Settings"], button_ [class_ "back", onClick (Open MainMenu)] [text "Back"]]
          , row
              "Look sensitivity"
              [ input_
                  [ type_ "range"
                  , min_ "0.5"
                  , max_ "6"
                  , step_ "0.1"
                  , value_ (ms m.sensitivity)
                  , onInput SetSensitivity
                  ]
              , span_ [] [text (ms m.sensitivity)]
              ]
          , row "Show frame timing" [checkbox m.showFrames ShowFrames]
          , row "Toggle GA" [checkbox m.toggleGa SetToggleGa]
          , row "Noise effects" [checkbox m.noise SetNoise]
          , div_ [class_ "head"] [h2_ [] [text "Keys"], span_ [class_ "note"] [text "Click a key to remove it"]]
          ]
            ++ [row name (map (key c) (chordsOf c m.bindings) ++ [add c]) | (c, name) <- commandNames]
            ++ [p_ [] [text "Orange keys do more than one thing."] | any (isShared m.bindings . snd) m.bindings]
            ++ [ div_ [class_ "foot"] $
                   if m.page == ConfirmReset
                     then -- Cancel is where Reset was, so that a double click resets nothing.
                       [ span_ [] [text "Reset all settings and keys?"]
                       , button_ [class_ "danger", onClick ResetSettings] [text "Yes, reset"]
                       , button_ [onClick (Open Settings)] [text "Cancel"]
                       ]
                     else [button_ [class_ "reset", onClick (Open ConfirmReset)] [text "Reset"]]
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
    checkbox on set = input_ [type_ "checkbox", checked_ on, onChecked (\(Miso.Checked new) -> set new)]
    key c chord =
      button_
        [class_ (if isShared m.bindings chord then "key shared" else "key"), onClick (SetBindings (delete (c, chord) m.bindings))]
        [text (ms (chordName chord))]
    add c = button_ [class_ "add", onClick (Open (Rebinding c))] [text "+"]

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

-- | The GA curve tuning panel, with the values as Haskell to paste into "Mparkour.Config".
tuning :: Model -> View () () Model Msg
tuning m =
  details_
    [class_ "tuning"]
    [ summary_ [] [text "GA curve tuning"]
    , div_
        [class_ "settings"]
        ( concat
            [ [ Html.label_ [] [text (k.knobLabel <> ": " <> ms (show (k.knobGet m.curve)))]
              , input_
                  [ type_ "range"
                  , min_ (ms (show k.lo))
                  , max_ (ms (show k.hi))
                  , step_ (ms (show k.stepBy))
                  , value_ (ms (show (k.knobGet m.curve)))
                  , onInput (SetCurve k)
                  ]
              ]
            | (_, k) <- curveKnobs
            ]
        )
    , button_ [onClick ResetCurve] [text "Reset"]
    , pre_ [] [text (ms (unlines [name <> " = " <> show (k.knobGet m.curve) | (name, k) <- curveKnobs]))]
    ]

main :: IO ()
main = do
  url <- mapUrl
  loaded <- fetchMap url
  case loaded of
    Nothing -> failure ("Couldn't load " <> url <> ".")
    Just (src, dev) -> case parseMap (fromMisoString src) of
      Left err -> failure (url <> ": " <> ms err)
      Right level -> do
        input <- Input.install
        audio <- Sound.new
        saved <- Storage.loadSettings
        forM_ saved $ \s -> Input.setSensitivity input (s.sensitivity / 1000)
        keys <- Storage.loadBindings
        Input.setBindings input keys
        bestTime <- Storage.loadBest (mapNameOf url)
        framesShown <- Storage.loadFlag "frames" False
        noise <- Storage.loadFlag "noise" True
        phone <- flip Web.get "matches" =<< Web.call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
        toggleGa <- Storage.loadFlag "toggle-ga" phone
        sceneRef <- newIORef Nothing
        drawMs <- newIORef 0
        startApp
          (Map.insert "input" BUBBLE defaultEvents)
          (component (initialModel level (mapNameOf url) saved keys bestTime framesShown noise toggleGa) (updateModel input audio drawMs phone) (viewModel sceneRef drawMs))
            { Miso.subs = rAFSub Frame : [watchMap url src | dev]
            }
  where
    failure msg = do
      body <- jsg "document" ! ("body" :: MisoString)
      setField body "textContent" msg

mapNameOf :: MisoString -> MisoString
mapNameOf = ms . reverse . takeWhile (/= '/') . reverse . fromMisoString

mapUrl :: IO MisoString
mapUrl = do
  search <- Web.get (jsg "location") "search" :: IO MisoString
  params <- Web.new "URLSearchParams" [search]
  name <- fromJSValUnchecked =<< Web.call params "get" ["map" :: MisoString]
  pure ("maps/" <> maybe "ground-run" (ms . filter safe . fromMisoString) name <> ".map")
  where
    safe c = isAlphaNum c || c `elem` ("-_" :: String)

-- | A file's text, and whether the server marked it as served for development.
fetchMap :: MisoString -> IO (Maybe (MisoString, Bool))
fetchMap url = (`Web.orElse` pure Nothing) $ do
  options <- Web.object ["cache" Web.:= ("no-store" :: MisoString)]
  response <- Web.await =<< Web.call (jsg "window") "fetch" (url, options)
  ok <- Web.get response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< Web.call headers "has" ["X-Mparkour-Dev" :: MisoString]
  text' <- fromJSValUnchecked =<< Web.await =<< Web.call response "text" ()
  pure (if ok then Just (text', dev) else Nothing)

-- | In development, polls the map and sends its text when it changes.
watchMap :: MisoString -> MisoString -> Sub Model Msg
watchMap url initial sink _ = go initial
  where
    go lastText = do
      threadDelay 250000
      new <- fetchMap url
      case fst <$> new of
        Just t | t /= lastText -> sink (MapChanged t) >> go t
        Just _ -> go lastText
        Nothing -> go lastText

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
