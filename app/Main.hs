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
import Control.Exception (SomeException, catch)
import Control.Monad (forM_, when)
import Data.Char (isAlphaNum, toLower)
import Data.Fixed (divMod')
import Data.IORef
import Data.List (delete, find, partition, (!?))
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import FrameStats (FrameStats, noFrames)
import FrameStats qualified
import Input (Input, Raw (..), RawKind (..))
import Input qualified
import Miso (DOMRef, Effect, Phase (BUBBLE), Sub, View, component, defaultEvents, put, rAFSub, startApp, sync, text)
import Miso qualified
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
import Mparkour.Scheme
import Mparkour.Sim
import Render qualified
import Sound (Sound (..))
import Sound qualified
import Storage (Options (..), defaultOptions)
import Storage qualified
import Text.Printf (printf)
import Text.Read (readMaybe)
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
  , options :: Options
  , page :: Page
  , best :: Maybe Double
  , mapName :: MisoString
  , sounds :: [Sound]
  , walked :: Double
  -- ^ Metres walked since the last footstep.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  , course :: Course
  , mapError :: Maybe MisoString
  -- ^ Why the latest map didn't load; the previous course stays.
  }

-- | The game as the page shows it: equal while the page looks the same, apart from
-- what 'showLive' keeps up to date. Miso builds the whole page again when this
-- changes, which takes longer than the rest of a frame.
newtype Screen = Screen Model

instance Eq Screen where
  Screen a == Screen b = shown a == shown b
    where
      shown m =
        ( (m.playing, m.started, m.page, m.options, m.best, m.course, m.mapError, m.frames)
        , (canGa (levelOf m) m.cur, m.cur.checkpoint, m.cur.deaths, m.cur.gaLeft, (\n -> (n.orbsHave, n.orbsNeed)) <$> m.cur.orbNotice, m.cur.finishedAt)
        )

-- | Everything the game loop works on.
data Game = Game
  { model :: IORef Model
  , input :: Input
  , audio :: Sound.Audio
  , scene :: IORef (Maybe Render.Scene3D)
  -- ^ Once the canvas is there.
  , drawMs :: IORef Double
  -- ^ How long the last frame took to draw.
  , defaults :: Options
  , phone :: Bool
  -- ^ The main pointer is a finger: show the touch buttons.
  }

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
  = -- | The game changed: show it.
    Show Model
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
  | -- | The name of the scheme to use, and the player's own ones.
    SetSchemes String [(String, Scheme)]
  | ResetSettings
  | MapChanged MisoString

initialModel :: Level -> MisoString -> Options -> Maybe Double -> Model
initialModel level name options bestTime =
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
    , options
    , page = MainMenu
    , best = bestTime
    , mapName = name
    , sounds = []
    , walked = 0
    , bhop = Nothing
    , course = Course 0 level
    , mapError = Nothing
    }
  where
    p0 = newPlayer level

restart :: Model -> Model
restart m =
  m{prev = p, cur = p, simTick = 0, simClock = 0, pending = [], inputLog = [], bhop = Nothing}
  where
    p = newPlayer m.course.level

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

-- | The game's own model changes in every frame, so it is kept here, not in miso.
update :: Game -> Msg -> Effect () () Screen Msg
update game = \case
  Show m -> put (Screen m)
  msg -> sync (run game msg >> Show <$> readIORef game.model)

-- | Runs and draws the game in every frame, right in the browser's callback. As a
-- message to 'update' it would come late: miso handles those one after another, and
-- waits for the next frame whenever it draws the page.
gameLoop :: Game -> Sub Screen Msg
gameLoop game sink = rAFSub id $ \t -> do
  nextFrame game t `catch` \(e :: SomeException) -> Miso.consoleError (ms (show e))
  sink . Show =<< readIORef game.model

nextFrame :: Game -> Double -> IO ()
nextFrame game t = do
  before <- readIORef game.model
  raws <- Input.drain game.input t
  (y, p) <- Input.currentLook game.input
  lastDraw <- readIORef game.drawMs
  let m = stepFrame t raws before{camYaw = y, camPitch = p, sounds = [], frames = if before.options.showFrames then FrameStats.record t lastDraw before.frames else noFrames}
  writeIORef game.model $! m
  when (m.options.bindings /= before.options.bindings) (useOptions game)
  forM_ m.best $ \b -> when (m.best /= before.best) (Storage.saveBest m.mapName b)
  mapM_ (Sound.play game.audio) m.sounds
  Sound.setGa game.audio (if m.playing then (.gaCharge) <$> m.cur.ga else Nothing)
  Sound.setGlide game.audio (m.playing && gliding m.cur)
  start <- Web.performanceNow
  readIORef game.scene >>= mapM_ (`Render.draw` frame m)
  writeIORef game.drawMs . subtract start =<< Web.performanceNow
  showLive m

-- | Applies and remembers the options.
useOptions :: Game -> IO ()
useOptions game = do
  m <- readIORef game.model
  applyOptions game.input m.options
  Storage.saveOptions m.options

run :: Game -> Msg -> IO ()
run game = \case
  Show _ -> pure ()
  Play -> Sound.resume game.audio >> Input.requestLock game.input
  SetSensitivity s -> change (\o -> o{sensitivity = fromMisoString s})
  SetCurve k s -> change (\o -> o{curve = k.knobSet (fromMisoString s) o.curve})
  ResetCurve -> change (\o -> o{curve = game.defaults.curve})
  Restart -> modify restart
  ShowFrames on -> change (\o -> o{showFrames = on})
  SetNoise on -> change (\o -> o{noise = on})
  SetToggleGa on -> change (\o -> o{toggleGa = on})
  Open page -> do
    modify (\m -> m{page})
    case page of Rebinding _ -> Input.captureKeys game.input; _other -> pure ()
  SetBindings bindings -> change (\o -> o{bindings})
  SetSchemes scheme ownSchemes -> change (\o -> o{scheme, ownSchemes})
  ResetSettings -> modify (\m -> m{page = Settings}) >> change (\o -> game.defaults{curve = o.curve, ownSchemes = o.ownSchemes})
  MapChanged src -> modify $ \m -> case parseMap (fromMisoString src) of
    Left err -> m{mapError = Just (ms err)}
    Right level ->
      let m' = m{course = Course (m.course.number + 1) level, mapError = Nothing}
       in -- Keep going unless the checkpoint is gone.
          if m.cur.checkpoint < length level.checkpoints then m' else restart m'
  where
    modify = modifyIORef' game.model
    change f = modify (\m -> m{options = f m.options}) >> useOptions game

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.setSensitivity input (o.sensitivity / 1000)
  Input.setBindings input o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> Web.call_ style "setProperty" (ms ("--" <> map toLower (show role)), ms (toHex colour))

schemeOf :: Options -> Scheme
schemeOf o = fromMaybe (concat (lookup defaultScheme builtIn)) (lookup o.scheme (builtIn ++ o.ownSchemes))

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
      Captured chord -> m{page = Settings, options = case m.page of Rebinding c -> m.options{bindings = bind c chord m.options.bindings}; _other -> m.options}
      RawEvent k
        | m.playing -> m{pending = m.pending ++ map (Event (runTime m r) r.rawYaw r.rawPitch) (if m.options.toggleGa then toggled k else [k])}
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
                  , bhop = if bhopped m.cur next then Just (next.pos.y, m.simTick) else m.bhop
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
levelOf m = m.course.level{gaCurve = m.options.curve}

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
        ++ [Launch g.gaCharge | isNothing after.ga, after.launchHeld, Just g <- [before.ga]]
        ++ [Bhop | bhopped before after]
        ++ [OrbPickup | Set.size after.collected > Set.size before.collected]
        ++ [if isJust after.finishedAt then CourseFinished else CheckpointReached | after.checkpoint > before.checkpoint]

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

viewScreen :: Game -> Screen -> View () () Screen Msg
viewScreen game (Screen m) =
  div_
    [class_ "game"]
    ( Canvas.canvas_ [id_ "view", Miso.key_ (ms (show scheme))] initScene pure
        : hud m
        ++ [touchButtons | game.phone, m.playing]
        ++ [if m.page == MainMenu then menu m else settings m | not m.playing]
    )
  where
    initScene :: DOMRef -> IO ()
    initScene dom = do
      mapM_ Render.close =<< readIORef game.scene
      writeIORef game.scene . Just =<< Render.setup (colourOf scheme) dom
    -- As the canvas's key, so that another scheme gets a new canvas with a new scene.
    scheme = schemeOf m.options

-- | Shows what changes in almost every frame, without miso: 'hud' leaves these empty.
showLive :: Model -> IO ()
showLive m = do
  Web.setText "time" (ms (clock (runSeconds p)))
  Web.setText "fps" (ms (round m.fps :: Int) <> " fps")
  -- The GA meter: charge while flying, else the cooldown.
  Web.setAttribute "gameter" "class" (if isJust p.ga then "charge" else if p.cooldown > 0 then "cooldown" else "ready")
  Web.setAttribute "gafill" "style" ("height: " <> ms (round (100 * clamp01 gaFill) :: Int) <> "%")
  where
    p = m.cur
    gaFill = maybe (1 - p.cooldown / gaCooldown) (.gaCharge) p.ga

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
    , bhop = (\(ground, at) -> (ground, (fromIntegral (m.simTick - at) - 1 + m.alpha) * tickDt)) <$> m.bhop
    , bhopStored = m.cur.bhopStored
    , gaReady = isNothing m.cur.ga && m.cur.cooldown <= 0 && hasUse m.cur
    , noise = m.options.noise
    }
  where
    lerpV a b t = a + t *^ (b - a)

-- | Only for touch screens. "Input" reads the commands from the ids.
touchButtons :: View () () Screen Msg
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

hud :: Model -> [View () () Screen Msg]
hud m =
  [ div_ [class_ ("crosshair" <> if canGa (levelOf m) p then " ready" else "")] []
  , div_
      [class_ "status"]
      ( [ div_ [] [text ("Checkpoint " <> ms (p.checkpoint + 1) <> " / " <> ms (length m.course.level.checkpoints))]
        , div_ [id_ "time"] []
        , div_ [] [text ("Deaths " <> ms p.deaths)]
        , div_ [id_ "fps"] []
        ]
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
    hintText = unwords (map onKeys (words (maybe "" (.cpHint) (m.course.level.checkpoints !? p.checkpoint))))
    -- Hints name the default keys.
    onKeys = \case
      "Shift" -> shortNames (Act GA) m.options.bindings
      "Space" -> shortNames (Act Jump) m.options.bindings
      w -> w

-- | A command's keys, for text.
keysFor :: Command -> Model -> MisoString
keysFor c m = ms (shortNames c m.options.bindings)

clock :: Double -> String
clock s = printf "%d:%05.2f" minutes seconds
  where
    (minutes, seconds) = s `divMod'` 60 :: (Int, Double)

menu :: Model -> View () () Screen Msg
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
    , p_ [] [text (maybe "" (\b -> "Best: " <> ms (clock b)) m.best)]
    , tuning m
    ]

-- | The settings: another page of the menu.
settings :: Model -> View () () Screen Msg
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
                  , value_ (ms m.options.sensitivity)
                  , onInput SetSensitivity
                  ]
              , span_ [] [text (ms m.options.sensitivity)]
              ]
          , row "Show frame timing" [checkbox m.options.showFrames ShowFrames]
          , row "Toggle GA" [checkbox m.options.toggleGa SetToggleGa]
          , row "Noise effects" [checkbox m.options.noise SetNoise]
          , row "Colorscheme" $
              [button_ [class_ (if name == chosen then "picked" else "pick"), onClick (SetSchemes name own)] [text (ms name)] | (name, _) <- builtIn ++ own]
                ++ [button_ [class_ "add", onClick (SetSchemes newName (own ++ [(newName, schemeOf m.options)]))] [text "+"]]
          ]
            ++ [ row (ms chosen) $
                   [Html.label_ [] [input_ [type_ "color", value_ (ms (toHex (colourOf scheme role))), onChange (recolour role)], text (ms label)] | (role, label) <- roles]
                     ++ [button_ [class_ "reset", onClick (SetSchemes defaultScheme (filter ((/= chosen) . fst) own))] [text "Delete"]]
               | Just scheme <- [lookup chosen own]
               ]
            ++ [div_ [class_ "head"] [h2_ [] [text "Keys"], span_ [class_ "note"] [text "Click a key to remove it"]]]
            ++ [row name (map (key c) (chordsOf c m.options.bindings) ++ [add c]) | (c, name) <- commandNames]
            ++ [p_ [] [text "Orange keys do more than one thing."] | any (isShared m.options.bindings . snd) m.options.bindings]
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
    own = m.options.ownSchemes
    chosen = m.options.scheme
    newName = fromMaybe "Custom" (find (`notElem` map fst own) ["Custom " <> show i | i <- [1 .. length own + 1]])
    recolour role hex = SetSchemes chosen [(name, if name == chosen then [(r, if r == role then colour else c) | (r, c) <- s] else s) | (name, s) <- own]
      where
        colour = fromMaybe 0 (readMaybe ("0x" <> drop 1 (fromMisoString hex)))
    key c chord =
      button_
        [class_ (if isShared m.options.bindings chord then "key shared" else "key"), onClick (SetBindings (delete (c, chord) m.options.bindings))]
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
tuning :: Model -> View () () Screen Msg
tuning m =
  details_
    [class_ "tuning"]
    [ summary_ [] [text "GA curve tuning"]
    , div_
        [class_ "settings"]
        ( concat
            [ [ Html.label_ [] [text (k.knobLabel <> ": " <> ms (show (k.knobGet m.options.curve)))]
              , input_
                  [ type_ "range"
                  , min_ (ms (show k.lo))
                  , max_ (ms (show k.hi))
                  , step_ (ms (show k.stepBy))
                  , value_ (ms (show (k.knobGet m.options.curve)))
                  , onInput (SetCurve k)
                  ]
              ]
            | (_, k) <- curveKnobs
            ]
        )
    , button_ [onClick ResetCurve] [text "Reset"]
    , pre_ [] [text (ms (unlines [name <> " = " <> show (k.knobGet m.options.curve) | (name, k) <- curveKnobs]))]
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
        Render.installShaders
        input <- Input.install
        audio <- Sound.new
        phone <- flip Web.get "matches" =<< Web.call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
        let defaults = defaultOptions phone
        options <- Storage.loadOptions defaults
        applyOptions input options
        bestTime <- Storage.loadBest (mapNameOf url)
        sceneRef <- newIORef Nothing
        drawMs <- newIORef 0
        let start = initialModel level (mapNameOf url) options bestTime
        model <- newIORef start
        let game = Game{model, input, audio, scene = sceneRef, drawMs, defaults, phone}
        startApp
          (Map.insert "input" BUBBLE defaultEvents)
          (component (Screen start) (update game) (viewScreen game)){Miso.subs = gameLoop game : [watchMap url src | dev]}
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
watchMap :: MisoString -> MisoString -> Sub Screen Msg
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
