{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim.
--
-- The course is a TrenchBroom map (web/maps), loaded before the game starts:
-- @maps/ground-run.map@, or @maps/NAME.map@ for @?map=NAME@ in the page's
-- address. When the server marks the map as served for development (@nix run
-- .#dev@ adds an X-Mparkour-Dev header), the game checks the map for changes a
-- few times a second and swaps it in, so a course can be edited in TrenchBroom
-- while it is played.
--
-- Every animation frame the app reads the input events that arrived, runs the
-- fixed 120 Hz sim up to the frame's time (an accumulator loop), and draws the
-- state interpolated between the last two ticks. The HUD and menus are miso
-- views; the 3D scene is drawn on a canvas with three.js.
module Main (main) where

import Control.Concurrent (threadDelay)
import Data.Char (isAlphaNum)
import Data.Fixed (divMod')
import Data.IORef
import Data.List (partition, (!?))
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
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
import Mparkour.Config (gaCooldown, glideFallSpeed, tickMs)
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Sim
import Render qualified
import Sound (Sound (..))
import Sound qualified
import Text.Printf (printf)
import Web qualified

data Model = Model
  { playing :: Bool
  -- ^ The pointer is locked and the run is going.
  , started :: Bool
  , prev :: PlayerState
  , cur :: PlayerState
  , simTick :: Int
  , simClock :: Double
  -- ^ Milliseconds of run time so far; stops while paused.
  , pending :: [Event]
  -- ^ Events for ticks not run yet.
  , inputLog :: [Event]
  -- ^ The run's input log, newest first: with the level and sim rate, it
  --   replays the run.
  , lastFrame :: Maybe Double
  , camYaw :: Double
  , camPitch :: Double
  , alpha :: Double
  , fps :: Double
  , prio :: TargetPriority
  , sensitivity :: Double
  , best :: Maybe Double
  , sounds :: [Sound]
  -- ^ The sounds of the ticks run this frame, oldest first.
  , curve :: GaCurve
  -- ^ The GA curve, from the tuning panel.
  , air :: AirControl
  -- ^ The air control, from the tuning panel.
  , course :: Course
  , mapError :: Maybe MisoString
  -- ^ Why the map's latest version didn't load; the course before it stays.
  }
  deriving stock (Eq)

-- | The course being played, numbered each time a map is loaded: levels
-- can't be compared, their numbers can.
data Course = Course {number :: Int, level :: Level}

instance Eq Course where
  a == b = a.number == b.number

data Msg
  = Frame Double
  | Stepped Double [Raw] (Double, Double)
  | Play
  | SetPriority TargetPriority
  | SetSensitivity MisoString
  | SetCurve Knob MisoString
  | ResetCurve
  | SetAir AirKnob MisoString
  | SetAirMode AirMode
  | ResetAir
  | Restart
  | MapChanged MisoString

initialModel :: Level -> Model
initialModel level =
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
    , prio = PreferBeam
    , sensitivity = 2.2
    , best = Nothing
    , sounds = []
    , curve = defaultGaCurve
    , air = defaultAirControl
    , course = Course 0 level
    , mapError = Nothing
    }
  where
    p0 = newPlayer level PreferBeam

restart :: Model -> Model
restart m =
  m{prev = p, cur = p, simTick = 0, simClock = 0, pending = [], inputLog = []}
  where
    p = newPlayer m.course.level m.prio

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

updateModel :: Input -> Sound.Audio -> Msg -> Effect () () Model Msg
updateModel input audio = \case
  Frame t -> sync (Stepped t <$> Input.drain input t <*> Input.currentLook input)
  Stepped t raws (y, p) -> do
    modify (\m -> stepFrame t raws m{camYaw = y, camPitch = p, sounds = []})
    m <- get
    sync_ $ do
      mapM_ (Sound.play audio) m.sounds
      Sound.setGlide audio (m.playing && gliding m.cur)
  Play -> sync_ (Sound.resume audio >> Input.requestLock input)
  SetPriority pr -> modify (\m -> restart m{prio = pr})
  SetSensitivity s -> do
    let v = fromMisoString s
    modify (\m -> m{sensitivity = v})
    sync_ (Input.setSensitivity input (v / 1000))
  SetCurve k s -> modify (\m -> m{curve = k.knobSet (fromMisoString s) m.curve})
  ResetCurve -> modify (\m -> m{curve = defaultGaCurve})
  SetAir k s -> modify (\m -> m{air = k.airSet (fromMisoString s) m.air})
  SetAirMode md -> modify (\m -> m{air = m.air{acMode = md}})
  ResetAir -> modify (\m -> m{air = defaultAirControl})
  Restart -> modify restart
  MapChanged src -> modify $ \m -> case parseMap (fromMisoString src) of
    Left err -> m{mapError = Just (ms err)}
    Right level ->
      let m' = m{course = Course (m.course.number + 1) level, mapError = Nothing}
       in -- Carry on where you are, unless your checkpoint is gone.
          if m.cur.checkpoint < length level.checkpoints then m' else restart m'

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
    -- An event's time on the run clock: how long before this frame it
    -- happened. It can't land in a tick that already ran.
    runTime m r = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))
    handle m r = case r.rawKind of
      LockChanged True -> m{playing = True, started = True}
      LockChanged False ->
        -- Paused: let go of everything held.
        m{playing = False, pending = m.pending ++ [Event (runTime m r) r.rawYaw r.rawPitch (Release a) | a <- Set.toList m.cur.held]}
      RestartKey -> restart m
      RawEvent k
        | m.playing -> m{pending = m.pending ++ [Event (runTime m r) r.rawYaw r.rawPitch k]}
        | otherwise -> m

runTicks :: Model -> Model
runTicks m0 = finish (go m0 (0 :: Int))
  where
    -- When the next tick ends, on the run clock.
    tickEnd m = fromIntegral (m.simTick + 1) * tickMs
    go m n
      | tickEnd m > m.simClock = m
      | n >= maxTicksPerFrame = m{simClock = fromIntegral m.simTick * tickMs}
      | otherwise =
          let (now, later) = partition ((< tickEnd m) . (.evTime)) m.pending
              next = tickPlayer (levelOf m) now m.cur
           in go
                m
                  { prev = m.cur
                  , cur = next
                  , simTick = m.simTick + 1
                  , pending = later
                  , inputLog = reverse now ++ m.inputLog
                  , sounds = m.sounds ++ soundsOf m.cur next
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

-- | The course, with the GA curve and air control from the tuning panel.
levelOf :: Model -> Level
levelOf m = m.course.level{gaCurve = m.curve, airControl = m.air}

data Knob = Knob {knobLabel :: MisoString, lo :: Double, hi :: Double, stepBy :: Double, knobGet :: GaCurve -> Double, knobSet :: Double -> GaCurve -> GaCurve}

-- | The tuning panel's sliders, by the name of their default in "Mparkour.Config".
curveKnobs :: [(String, Knob)]
curveKnobs =
  [ ("gaSpeed", Knob "Flight speed (m/s)" 8 40 0.5 (.gcSpeed) (\v c -> c{gcSpeed = v}))
  , ("gaAccel", Knob "Turn acceleration (m/s²)" 20 1000 5 (.gcAccel) (\v c -> c{gcAccel = v}))
  , ("endWindowDistance", Knob "End window starts at (m)" 2 15 0.1 (.gcEndWindow) (\v c -> c{gcEndWindow = v}))
  , ("endWindowMaxBlend", Knob "End blend toward camera" 0 1 0.01 (.gcEndBlend) (\v c -> c{gcEndBlend = v}))
  , ("gaEase", Knob "Ease-out rate (1/s)" 0.5 8 0.05 (.gcEase) (\v c -> c{gcEase = v}))
  , ("gaRelease", Knob "Release below speed (m/s)" 0 15 0.1 (.gcRelease) (\v c -> c{gcRelease = v}))
  ]

data AirKnob = AirKnob {airLabel :: MisoString, airLo :: Double, airHi :: Double, airStep :: Double, airGet :: AirControl -> Double, airSet :: Double -> AirControl -> AirControl}

-- | The air control sliders, by the name of their default in "Mparkour.Config".
airKnobs :: [(String, AirKnob)]
airKnobs =
  [ ("airAccel", AirKnob "Sideways acceleration (m/s²)" 5 80 0.5 (.acAccel) (\v c -> c{acAccel = v}))
  , ("airMaxSpeed", AirKnob "Air speed (m/s)" 3 12 0.1 (.acMaxSpeed) (\v c -> c{acMaxSpeed = v}))
  , ("airDrain", AirKnob "Drain above air speed (1/s)" 0 6 0.1 (.acDrain) (\v c -> c{acDrain = v}))
  , ("airTurnRate", AirKnob "Turn rate, Rotate and Hybrid (deg/s)" 30 720 5 (.acTurnRate) (\v c -> c{acTurnRate = v}))
  ]

-- | What a tick sounds like.
soundsOf :: PlayerState -> PlayerState -> [Sound]
soundsOf before after
  | after.deaths > before.deaths = [Death]
  | otherwise =
      [Land (negate before.vel.y) | not before.grounded, after.grounded, before.vel.y < -1]
        ++ [GaStart | isNothing before.ga, isJust after.ga]
        ++ [OrbPickup | Set.size after.collected > Set.size before.collected]
        ++ [CheckpointReached | after.checkpoint > before.checkpoint]

-- | Glide: jump held in the air with the fall clamped.
gliding :: PlayerState -> Bool
gliding p = Set.member Jump p.held && not p.grounded && isNothing p.ga && p.vel.y <= 1e-6 - glideFallSpeed

-- * View

viewModel :: IORef (Maybe Render.Scene3D) -> Model -> View () () Model Msg
viewModel sceneRef m =
  div_
    [class_ "game"]
    ( Canvas.canvas_ [id_ "view"] initScene drawScene
        : hud m
        ++ [menu m | not m.playing]
    )
  where
    initScene :: DOMRef -> IO ()
    initScene dom = writeIORef sceneRef . Just =<< Render.setup dom
    drawScene :: () -> IO ()
    drawScene () = readIORef sceneRef >>= mapM_ (`Render.draw` frame m)

-- | The interpolated view of the current state.
frame :: Model -> Render.Frame
frame m =
  Render.Frame
    { level = m.course.level
    , levelNumber = m.course.number
    , -- A respawn jumps; everything else is interpolated.
      eye = if norm (eyePos m.cur - eyePos m.prev) > 3 then eyePos m.cur else lerpV (eyePos m.prev) (eyePos m.cur) m.alpha
    , yaw = if m.playing then m.camYaw else m.cur.yaw
    , pitch = if m.playing then m.camPitch else m.cur.pitch
    , target = if isJust m.cur.ga then (.gaCrystal) <$> m.cur.ga else gaTarget (levelOf m) m.cur
    , beamed = fst <$> m.cur.beam
    , checkpoint = m.cur.checkpoint
    , collected = m.cur.collected
    , sinceGa = (.gaTime) <$> m.cur.ga
    , gaReady = isNothing m.cur.ga && m.cur.cooldown <= 0 && hasUse m.cur
    }
  where
    lerpV a b t = a + t *^ (b - a)

hud :: Model -> [View () () Model Msg]
hud m =
  [ div_ [class_ ("crosshair" <> if canGa (levelOf m) p then " ready" else "")] []
  , div_ [class_ "timer"] [text (ms (clock (runSeconds p)))]
  , div_
      [class_ "status"]
      [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length m.course.level.checkpoints))]
      , div_ [] [text ("Deaths " <> ms p.deaths)]
      , div_ [] [text (ms (round m.fps :: Int) <> " fps")]
      ]
  , -- The GA meter: vertical, right of the crosshair. Charge while flying,
    -- the cooldown filling back up otherwise.
    div_
      [class_ ("gameter " <> if isJust p.ga then "charge" else if p.cooldown > 0 then "cooldown" else "ready")]
      [div_ [class_ "fill", CSS.style_ [CSS.height (ms (round (100 * clamp01 gaFill) :: Int) <> "%")]] []]
  ]
    ++ [div_ [class_ "gaunlimited"] [text "∞"] | p.gaLeft == Unlimited]
    ++ [div_ [class_ "hint"] [text (ms hintText)] | not (null hintText)]
    ++ [ div_ [class_ "orbnotice"] [text ("Pick up the " <> (if n.orbsNeed == 1 then "orb" else "orbs") <> ". " <> ms n.orbsHave <> "/" <> ms n.orbsNeed)]
       | Just n <- [p.orbNotice]
       ]
    ++ [div_ [class_ "maperror"] [text ("The map didn't load: " <> e)] | Just e <- [m.mapError]]
    ++ [div_ [class_ "finished"] [text ("Finished in " <> ms (clock (runSeconds p)) <> ". Free mode: the ground is safe and GA is unlimited. Shift + F + E to run again")] | isJust p.finishedAt]
  where
    p = m.cur
    gaFill = case p.ga of
      Just g -> g.gaCharge
      Nothing -> 1 - p.cooldown / gaCooldown
    hintText = maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint)

-- | Minutes and seconds, to the hundredth.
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
    , div_
        [class_ "controls"]
        [ table_
            []
            [ tr_ [] [td_ [] [text k], td_ [] [text v]]
            | (k, v) <-
                [ ("Mouse", "Look")
                , ("W A S D", "Move")
                , ("Shift (hold)", "fly to the targeted crystal. This is called GA")
                , ("Space", "Jump. Hold in the air to glide. in GA: slingshot where you are looking. ")
                , ("C", "Crouch. in GA: superjump")
                , ("Left click", "Beam a crystal to keep it targeted without sight for 1.5s")
                , ("R", "Reset to the last checkpoint")
                , ("Shift + F + E", "Restart the whole run")
                , ("Esc", "Pause")
                ]
            ]
        ]
    , div_
        [class_ "settings"]
        [ Html.label_ [] [text "GA target priority "]
        , div_
            [class_ "choices"]
            [ button_ [class_ (if m.prio == pr then "on" else ""), onClick (SetPriority pr)] [text name]
            | (pr, name) <- [(PreferBeam, "Prefer beam"), (PreferFacing, "Prefer facing"), (FacingOnly, "Facing only")]
            ]
        , Html.label_ [] [text ("Mouse sensitivity " <> ms m.sensitivity)]
        , input_
            [ type_ "range"
            , min_ "0.5"
            , max_ "6"
            , step_ "0.1"
            , value_ (ms m.sensitivity)
            , onInput SetSensitivity
            ]
        ]
    , p_ [] [text (maybe "" (\b -> "Best: " <> ms (clock b)) m.best)]
    , airTuning m
    , tuning m
    ]

-- | The GA curve tuning panel: sliders that change the curve live, and the
-- values as Haskell, ready to paste into "Mparkour.Config".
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

-- | The air control panel: the mode and its constants, live.
airTuning :: Model -> View () () Model Msg
airTuning m =
  details_
    [class_ "tuning"]
    [ summary_ [] [text "Air control tuning"]
    , div_
        [class_ "settings"]
        ( [ button_ [onClick (SetAirMode md)] [text ((if m.air.acMode == md then "● " else "○ ") <> ms (show md))]
          | md <- [minBound .. maxBound]
          ]
            ++ concat
              [ [ Html.label_ [] [text (k.airLabel <> ": " <> ms (show (k.airGet m.air)))]
                , input_
                    [ type_ "range"
                    , min_ (ms (show k.airLo))
                    , max_ (ms (show k.airHi))
                    , step_ (ms (show k.airStep))
                    , value_ (ms (show (k.airGet m.air)))
                    , onInput (SetAir k)
                    ]
                ]
              | (_, k) <- airKnobs
              ]
        )
    , button_ [onClick ResetAir] [text "Reset"]
    , pre_ [] [text (ms (unlines (("mode = " <> show m.air.acMode) : [name <> " = " <> show (k.airGet m.air) | (name, k) <- airKnobs])))]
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
        sceneRef <- newIORef Nothing
        startApp
          (Map.insert "input" BUBBLE defaultEvents)
          (component (initialModel level) (updateModel input audio) (viewModel sceneRef))
            { Miso.subs = rAFSub Frame : [watchMap url src | dev]
            }
  where
    failure msg = do
      body <- jsg "document" ! ("body" :: MisoString)
      setField body "textContent" msg

-- | Where the course's map is: @maps/NAME.map@ for @?map=NAME@, else Ground Run.
mapUrl :: IO MisoString
mapUrl = do
  search <- Web.get (jsg "location") "search" :: IO MisoString
  params <- Web.new "URLSearchParams" [search]
  name <- fromJSValUnchecked =<< Web.call params "get" ["map" :: MisoString]
  pure ("maps/" <> maybe "ground-run" (ms . filter safe . fromMisoString) name <> ".map")
  where
    safe c = isAlphaNum c || c `elem` ("-_" :: String)

-- | A file's text, unless it can't be fetched, and whether the server marked
-- it as served for development.
fetchMap :: MisoString -> IO (Maybe (MisoString, Bool))
fetchMap url = (`Web.orElse` pure Nothing) $ do
  options <- Web.object ["cache" Web.:= ("no-store" :: MisoString)]
  response <- Web.await =<< Web.call (jsg "window") "fetch" (url, options)
  ok <- Web.get response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< Web.call headers "has" ["X-Mparkour-Dev" :: MisoString]
  text' <- fromJSValUnchecked =<< Web.await =<< Web.call response "text" ()
  pure (if ok then Just (text', dev) else Nothing)

-- | Checks the map a few times a second, in development, and sends its text
-- when it has changed.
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
