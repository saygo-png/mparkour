{-# LANGUAGE OverloadedStrings #-}

-- | Browser input as timestamped sim events (AGENTS.md section 11). Times come
-- from @event.timeStamp@, not from when the game reads them.
module Input (
  Input,
  Raw (..),
  RawKind (..),
  install,
  drain,
  currentLook,
  configure,
  captureKeys,
  play,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (evaluate)
import Control.Monad (unless, void, when)
import Data.IORef
import Data.List (delete, isInfixOf, partition, (\\))
import Miso.DSL hiding (call, new, (!!))
import Miso.String (MisoString, fromMisoString)
import Mparkour.Bindings
import Mparkour.Sim (Action (..), EventKind (..))
import Text.Read (readMaybe)
import Web

data RawKind
  = RawEvent EventKind
  | -- | Start the run again from the first checkpoint.
    Restarted
  | -- | Playing starts or stops.
    PlayingChanged Bool
  | -- | The keys pressed after 'captureKeys'; none when cancelled with Escape.
    Captured Chord
  deriving stock (Eq, Show)

-- | An input event: time (ms, the page's clock), what happened, and the look direction.
data Raw = Raw
  { rawTime :: Double
  , rawKind :: RawKind
  , rawYaw :: Double
  , rawPitch :: Double
  }
  deriving stock (Eq, Show)

-- | The browser's listeners put each event in here, with the pure functions below.
newtype Input = Input (IORef State)

data State = State
  { queue :: [Raw]
  -- ^ Newest first.
  , look :: (Double, Double)
  -- ^ Yaw and pitch.
  , sensitivity :: Double
  -- ^ Radians per pixel of mouse movement.
  , bindings :: Bindings
  , mode :: Mode
  , started :: Bool
  -- ^ Has played before, so Escape goes on.
  , down :: [Key]
  -- ^ The keys and mouse buttons held, in the order they were pressed.
  , touch :: Bool
  -- ^ The last press on the page was a finger's: it plays without the lock.
  , finger :: (Double, Double)
  -- ^ Where the finger that looks around was last.
  , steering :: [Action]
  -- ^ Where the touch joystick goes.
  }

-- | What the keys are for.
data Mode
  = InMenu
  | -- | The next keys are for a binding.
    Capturing
  | Playing
  deriving stock (Eq)

-- * What events do

push :: Double -> RawKind -> State -> State
push t kind s = s{queue = Raw t kind yaw pitch : s.queue}
  where
    (yaw, pitch) = s.look

-- | A command's binding or touch button goes down or up.
command :: Double -> Bool -> Command -> State -> State
command t pressed = \case
  Act a -> push t (RawEvent ((if pressed then Press else Release) a))
  BackToCheckpoint | pressed -> push t (RawEvent Respawn)
  RestartRun | pressed -> push t Restarted
  BackToCheckpoint -> id
  RestartRun -> id

commands :: Double -> Bool -> [Command] -> State -> State
commands t pressed cs s = foldl' (flip (command t pressed)) s cs

-- | Playing starts or stops.
setPlaying :: Double -> Bool -> State -> State
setPlaying t on s = push t (PlayingChanged on) s{mode = if on then Playing else InMenu, started = True, down = [], steering = []}

-- | A key or mouse button went down (or repeats) or up.
keyChanged :: Double -> Bool -> Bool -> Key -> State -> State
keyChanged t pressed isRepeat key s = case s.mode of
  InMenu
    | key == "Escape", pressed, not isRepeat, s.started -> setPlaying t True s
    | otherwise -> s
  Capturing
    | key == "Escape" -> captured []
    | not pressed -> if key `elem` s.down then captured s.down else s
    | isRepeat -> s
    | otherwise -> s{down = after}
  Playing
    | isRepeat -> s
    | key == "Escape" -> if pressed then setPlaying t False s else s
    | pressed -> commands t True (held after \\ held s.down) s{down = after}
    | otherwise -> commands t False (held s.down \\ held after) s{down = after}
  where
    after = delete key s.down <> [key | pressed]
    held = heldCommands s.bindings
    captured chord = push t (Captured chord) s{mode = InMenu, down = []}

-- | Whether the game uses a key now, so that the browser shouldn't: Space scrolls,
-- mouse 4 goes back.
claims :: State -> Key -> Bool
claims s key = s.mode == Capturing || s.mode == Playing && any (elem key . snd) s.bindings

-- | The mouse or a finger moved by so many pixels.
turn :: Double -> Double -> Double -> State -> State
turn t dx dy s = push t (RawEvent Look) s{look = turned, queue = earlier}
  where
    (yaw, pitch) = s.look
    turned = (wrap (yaw - dx * s.sensitivity), max (-limit) (min limit (pitch - dy * s.sensitivity)))
    limit = 89 * pi / 180
    wrap a
      | a > pi = a - 2 * pi
      | a < -pi = a + 2 * pi
      | otherwise = a
    -- Of consecutive look changes only the last one counts.
    earlier = case s.queue of
      Raw{rawKind = RawEvent Look} : rest -> rest
      queue -> queue

-- | The finger that looks around moved. A thumb has less room than a mouse.
drag :: Double -> (Double, Double) -> State -> State
drag t at@(x, y) s = (turn t (3 * (x - x0)) (3 * (y - y0)) s){finger = at}
  where
    (x0, y0) = s.finger

-- | The joystick goes in these directions.
steer :: Double -> [Action] -> State -> State
steer t going s = commands t True (map Act (going \\ s.steering)) (commands t False (map Act (s.steering \\ going)) s){steering = going}

-- | Playing by touch. A touch sends mouse events too, which don't count then.
byTouch :: State -> Bool
byTouch s = s.mode == Playing && s.touch

-- * The browser's side

install :: IO Input
install = do
  ref <- newIORef State{queue = [], look = (0, 0), sensitivity = 0, bindings = [], mode = InMenu, started = False, down = [], touch = False, finger = (0, 0), steering = []}
  win <- jsg "window"
  doc <- jsg "document"
  let listen target name handler = do
        cb <- syncCallback1 handler
        keepForever cb
        call_ target "addEventListener" (name :: MisoString, cb)
      change = modifyIORef' ref
      keyEvent pressed isRepeat code e = do
        s <- readIORef ref
        when (claims s code) $ call_ e "preventDefault" ()
        t <- eventTime e
        change (keyChanged t pressed isRepeat code)
        when pressed $ matchLock ref
      key pressed e = do
        code <- fromMisoString <$> get e "code"
        isRepeat <- get e "repeat"
        keyEvent pressed isRepeat code e
      button pressed e = do
        s <- readIORef ref
        b <- get e "button"
        unless (byTouch s) $ keyEvent pressed False ("Mouse" <> show (b + 1 :: Int)) e
      -- The touch buttons (View) have their command as id.
      touchButton pressed e = do
        name <- targetId e
        t <- eventTime e
        case name of
          -- On release, so that the click still finds the button.
          "pause" -> unless pressed $ change (setPlaying t False)
          "joystick" -> change . steer t =<< if pressed then directions e else pure []
          _ -> mapM_ (change . command t pressed) (readMaybe name)
      targetId e = fromMisoString <$> get (e ! "target") "id" :: IO String
      -- Fingers on the right half look around, also from a button.
      whenLooking e act = do
        at@(x, _) <- (,) <$> get e "clientX" <*> get e "clientY"
        width <- get win "innerWidth"
        when (x > width / 2) $ act at
  listen win "keydown" (key True)
  listen win "keyup" (key False)
  listen win "mousedown" (button True)
  listen win "mouseup" (button False)
  -- The right button can be bound.
  listen win "contextmenu" $ \e -> call_ e "preventDefault" ()
  -- Keys released in another window are never seen.
  listen win "blur" $ \_ -> change (\s -> s{down = []})
  listen win "mousemove" $ \e -> do
    s <- readIORef ref
    when (s.mode == Playing && not s.touch) $ do
      (dx, dy) <- movement e
      t <- eventTime e
      change (turn t dx dy)
  listen win "pointerdown" $ \e -> do
    device <- get e "pointerType"
    change (\s -> s{touch = device == ("touch" :: MisoString)})
    whenLooking e $ \at -> change (\s -> s{finger = at})
    touchButton True e
  listen win "pointermove" $ \e -> do
    s <- readIORef ref
    when (byTouch s) $ do
      t <- eventTime e
      whenLooking e (change . drag t)
      name <- targetId e
      when (name == "joystick") $ touchButton True e
  listen win "pointerup" (touchButton False)
  listen win "pointercancel" (touchButton False)
  listen doc "pointerlockchange" $ \e -> do
    t <- eventTime e
    s <- readIORef ref
    isLocked <- pointerLocked
    if isLocked then matchLock ref else when (s.mode == Playing) $ change (setPlaying t False)
  pure (Input ref)

-- | The way from the joystick's centre to the finger, in eight directions like the keys.
directions :: JSVal -> IO [Action]
directions e = do
  box <- call (e ! "target") "getBoundingClientRect" ()
  let fromCentre at start size = (\x x0 w -> x - x0 - w / 2 :: Double) <$> get e at <*> get box start <*> get box size
  x <- fromCentre "clientX" "left" "width"
  y <- fromCentre "clientY" "top" "height"
  -- Two directions overlap on the diagonals. Near the centre it rests.
  let far d = d > max 10 (0.38 * sqrt (x * x + y * y))
  pure [a | (a, d) <- [(Forward, -y), (Back, y), (StrafeLeft, -x), (StrafeRight, x)], far d]

-- | The event's @timeStamp@, or now when that's broken (Firefox on Wayland gives
-- pointer-locked moves a bogus ~-9.2e15).
eventTime :: JSVal -> IO Double
eventTime e = do
  now <- Web.performanceNow
  t <- timeStamp e
  pure (if not (isNaN t || isInfinite t) && t > 0 && t <= now + 1000 then t else now)

pointerLocked :: IO Bool
pointerLocked = not <$> isNull (jsg "document" ! "pointerLockElement")

-- | The events up to a frame's time (ms), oldest first; later ones wait for the next frame.
drain :: Input -> Double -> IO [Raw]
drain (Input ref) t = atomicModifyIORef' ref $ \s ->
  let (later, ready) = partition ((> t) . (.rawTime)) s.queue in (s{queue = later}, reverse ready)

-- | Yaw and pitch.
currentLook :: Input -> IO (Double, Double)
currentLook (Input ref) = (.look) <$> readIORef ref

-- | Sets the look sensitivity (radians per pixel) and the bindings.
configure :: Input -> Double -> Bindings -> IO ()
configure (Input ref) sensitivity bindings = modifyIORef' ref (\s -> s{sensitivity, bindings})

-- | Takes the next keys for a binding: every key held when the first one goes
-- up. 'Captured' tells which.
captureKeys :: Input -> IO ()
captureKeys (Input ref) = modifyIORef' ref (\s -> s{mode = Capturing, down = []})

-- | Starts playing: with the pointer locked, or on a touch screen, which has no
-- pointer to lock, in fullscreen.
play :: Input -> IO ()
play (Input ref) = do
  t <- performanceNow
  modifyIORef' ref (setPlaying t True)
  s <- readIORef ref
  if s.touch
    then do
      root <- jsg "document" ! "documentElement"
      canFullscreen <- not <$> isUndefined (root ! "requestFullscreen")
      when canFullscreen $
        (forget =<< call root "requestFullscreen" . (: []) =<< object ["navigationUI" := ("hide" :: MisoString)]) `orElse` pure ()
    else matchLock ref

-- | Locks the pointer while playing with a mouse, and frees it in the menu.
--
-- Browsers don't let Escape lock the pointer again after it freed it, so this runs
-- on every key and click: the next one locks it. Chromium refuses for 1.25 s after
-- Escape, so a refused lock is asked for again.
matchLock :: IORef State -> IO ()
matchLock ref = do
  s <- readIORef ref
  isLocked <- pointerLocked
  let wanted = s.mode == Playing && not s.touch
  when (wanted && not isLocked) $ background (lockPointer `orElse` (threadDelay 1300000 >> retry))
  when (not wanted && isLocked) $ call_ (jsg "document") "exitPointerLock" ()
  where
    retry = do
      s <- readIORef ref
      isLocked <- pointerLocked
      when (s.mode == Playing && not isLocked) lockPointer

-- | Asks for raw movement where available. Linux browsers turn
-- @unadjustedMovement@ down, and a retry comes too late, so Linux asks without it.
lockPointer :: IO ()
lockPointer = do
  body <- jsg "document" ! "body"
  linux <- onLinux
  let request options = void . evaluate =<< await =<< call body "requestPointerLock" options
      raw = request . pure =<< object ["unadjustedMovement" := True]
  if linux then request [] else raw `orElse` request []

onLinux :: IO Bool
onLinux = do
  platform <- fromMisoString <$> get (jsg "navigator") "platform"
  agent <- fromMisoString <$> get (jsg "navigator") "userAgent"
  pure ("Linux" `isInfixOf` platform && not ("Android" `isInfixOf` (agent :: String)))
