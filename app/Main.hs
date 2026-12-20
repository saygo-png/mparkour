{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The browser game: a miso app around the pure sim.

Every animation frame the app reads the input events that arrived, runs the
fixed 120 Hz sim up to the frame's time (an accumulator loop), and draws the
state interpolated between the last two ticks. The HUD and menus are miso
views; the 3D scene is drawn on a canvas with three.js.
-}
module Main (main) where

import Data.Fixed (divMod')
import Data.IORef
import Data.List (partition)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Input (Input, Raw (..), RawKind (..))
import Input qualified
import Miso (DOMRef, Effect, Phase (BUBBLE), View, component, defaultEvents, get, modify, rAFSub, startApp, sync, sync_, text)
import Miso qualified
import Miso.CSS qualified as CSS
import Miso.Canvas qualified as Canvas
import Miso.Html.Element hiding (label_)
import Miso.Html.Element qualified as Html
import Miso.Html.Event
import Miso.Html.Property
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Config (descentFallSpeed, gaCooldown, tickMs)
import Mparkour.Course (course)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Sim
import Render qualified
import Sound (Sound (..))
import Sound qualified
import Text.Printf (printf)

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
  {- ^ The run's input log, newest first: with the level and sim rate, it
  replays the run.
  -}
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
  }
  deriving stock (Eq)

data Msg
  = Frame Double
  | Stepped Double [Raw] (Double, Double)
  | Play
  | SetPriority TargetPriority
  | SetSensitivity MisoString
  | SetCurve Int MisoString
  | ResetCurve
  | Restart

initialModel :: Model
initialModel =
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
    }
  where
    p0 = newPlayer course PreferBeam

restart :: Model -> Model
restart m =
  m{prev = p, cur = p, simTick = 0, simClock = 0, pending = [], inputLog = []}
  where
    p = newPlayer course m.prio

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

updateModel :: Input -> Sound.Audio -> Msg -> Effect () () Model Msg
updateModel input audio = \case
  Frame t -> sync (Stepped t <$> Input.drain input <*> Input.currentLook input)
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
  SetCurve i s -> modify (\m -> m{curve = (snd (curveKnobs !! i)).knobSet (fromMisoString s) m.curve})
  ResetCurve -> modify (\m -> m{curve = defaultGaCurve})
  Restart -> modify restart

stepFrame :: Double -> [Raw] -> Model -> Model
stepFrame t raws m0 =
  runTicks
    m1
      { lastFrame = Just t
      , fps = if frameMs > 0 then 0.95 * m0.fps + 0.05 * (1000 / frameMs) else m0.fps
      }
  where
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = foldl handle m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock} raws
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
       in m
            { alpha = max 0 (min 1 ((m.simClock - fromIntegral m.simTick * tickMs) / tickMs))
            , best = case (m.prev.finishedAt, m.cur.finishedAt) of
                -- Just finished.
                (Nothing, Just _) -> Just (maybe time (min time) m.best)
                _ -> m.best
            }

-- | The course, with the GA curve from the tuning panel.
levelOf :: Model -> Level
levelOf m = course{gaCurve = m.curve}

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

-- | What a tick sounds like.
soundsOf :: PlayerState -> PlayerState -> [Sound]
soundsOf before after
  | after.deaths > before.deaths = [Death]
  | otherwise =
      [Land (negate before.vel.v3y) | not before.grounded, after.grounded, before.vel.v3y < -1]
        ++ [GaStart | isNothing before.ga, isJust after.ga]
        ++ [OrbPickup | Set.size after.collected > Set.size before.collected]
        ++ [CheckpointReached | after.checkpoint > before.checkpoint]

-- | Angelic Descent: jump held in the air with the fall clamped.
gliding :: PlayerState -> Bool
gliding p = Set.member Jump p.held && not p.grounded && isNothing p.ga && p.vel.v3y <= 1e-6 - descentFallSpeed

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
    initScene dom = writeIORef sceneRef . Just =<< Render.setup course dom
    drawScene :: () -> IO ()
    drawScene () = readIORef sceneRef >>= mapM_ (`Render.draw` frame m)

-- | The interpolated view of the current state.
frame :: Model -> Render.Frame
frame m =
  Render.Frame
    { -- A respawn jumps; everything else is interpolated.
      eye = if vmag (eyePos m.cur - eyePos m.prev) > 3 then eyePos m.cur else lerpV (eyePos m.prev) (eyePos m.cur) m.alpha
    , yaw = if m.playing then m.camYaw else m.cur.yaw
    , pitch = if m.playing then m.camPitch else m.cur.pitch
    , target = if isJust m.cur.ga then (.gaBot) <$> m.cur.ga else gaTarget (levelOf m) m.cur
    , beamed = fst <$> m.cur.beam
    , checkpoint = m.cur.checkpoint
    , collected = m.cur.collected
    , sinceGa = (.gaTime) <$> m.cur.ga
    , gaReady = isNothing m.cur.ga && m.cur.cooldown <= 0 && hasUse m.cur
    }
  where
    lerpV a b t = a + t *| (b - a)

hud :: Model -> [View () () Model Msg]
hud m =
  [ div_ [class_ ("crosshair" <> if canGa (levelOf m) p then " ready" else "")] []
  , div_ [class_ "timer"] [text (ms (clock (runSeconds p)))]
  , div_
      [class_ "status"]
      [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length course.checkpoints))]
      , div_ [] [text ("Deaths " <> ms p.deaths)]
      , div_ [] [text (ms (round m.fps :: Int) <> " fps")]
      ]
  , -- The GA meter: vertical, right of the crosshair. Charge while flying,
    -- the cooldown filling back up otherwise.
    div_
      [class_ ("gameter " <> if isJust p.ga then "charge" else if p.cooldown > 0 then "cooldown" else "ready")]
      [div_ [class_ "fill", CSS.style_ [CSS.height (ms (round (100 * max 0 (min 1 gaFill)) :: Int) <> "%")]] []]
  ]
    ++ [div_ [class_ "gaunlimited"] [text "∞"] | isNothing p.gaLeft]
    ++ [ div_ [class_ "hint"] [text (ms hintText)]
       ]
    ++ [div_ [class_ "finished"] [text ("Finished in " <> ms (clock (runSeconds p)) <> ". Free mode: the ground is safe and GA is unlimited. Shift + F + E to run again")] | isJust p.finishedAt]
  where
    p = m.cur
    gaFill = case p.ga of
      Just g -> g.gaCharge
      Nothing -> 1 - p.cooldown / gaCooldown
    hintText = (course.checkpoints !! p.checkpoint).cpHint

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
    , p_ [] [text "Reach every checkpoint. Touch the ground outside a checkpoint circle and you go back."]
    , button_ [class_ "play", onClick Play] [text (if m.started then "Resume" else "Click to play")]
    , div_
        [class_ "controls"]
        [ table_
            []
            [ tr_ [] [td_ [] [text k], td_ [] [text v]]
            | (k, v) <-
                [ ("Mouse", "look")
                , ("W A S D", "move")
                , ("Shift (hold)", "Guardian Angel: fly to the targeted bot; release to cancel")
                , ("Space", "jump; in GA: slingshot where you look; hold in the air to glide")
                , ("C", "crouch; in GA: superjump")
                , ("Left click", "beam a bot: keeps it targeted without sight for 1.5 s")
                , ("R", "back to the last checkpoint")
                , ("Shift + F + E", "restart the whole run")
                , ("Esc", "pause")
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
    , tuning m
    ]

{- | The GA curve tuning panel: sliders that change the curve live, and the
values as Haskell, ready to paste into "Mparkour.Config".
-}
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
                  , onInput (SetCurve i)
                  ]
              ]
            | (i, (_, k)) <- zip [0 ..] curveKnobs
            ]
        )
    , button_ [onClick ResetCurve] [text "Reset"]
    , pre_ [] [text (ms (unlines [name <> " = " <> show (k.knobGet m.curve) | (name, k) <- curveKnobs]))]
    ]

main :: IO ()
main = do
  input <- Input.install
  audio <- Sound.new
  sceneRef <- newIORef Nothing
  startApp
    (Map.insert "input" BUBBLE defaultEvents)
    (component initialModel (updateModel input audio) (viewModel sceneRef)){Miso.subs = [rAFSub Frame]}

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
