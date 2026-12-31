-- | Browser input as timestamped sim events (AGENTS.md section 11). Times come
-- from @event.timeStamp@, not from when the game reads them.
module Input (Input, Raw (..), RawKind (..), install, drain, currentLook, configure, captureKeys, requestLock) where

import Data.Map qualified as Map
import Data.Text qualified as T
import Miso.DSL (syncCallback1)
import Miso.FFI (now)
import Mparkour.Bindings
import Mparkour.Sim (Action (..))
import Web

data RawKind
  = -- | Looked somewhere else.
    Looked
  | -- | A command's binding or touch button went down or up.
    Commanded Command Bool
  | LockChanged Bool
  | -- | The keys pressed after 'captureKeys'; none when cancelled with Escape.
    Captured Chord
  deriving stock (Eq, Show)

-- | An input event: time (ms, the page's clock), what happened, and the look direction.
data Raw = Raw {rawTime :: Double, rawKind :: RawKind, rawYaw :: Double, rawPitch :: Double}
  deriving stock (Eq, Show)

-- | The browser's listeners put each event in here, with the pure functions below.
newtype Input = Input (IORef Inputs)

data Inputs = Inputs
  { queue :: [Raw]
  -- ^ Newest first.
  , looking :: (Double, Double)
  -- ^ Yaw and pitch.
  , sensitivity :: Double
  -- ^ Radians per pixel of mouse movement.
  , bindings :: Bindings
  , mode :: Mode
  , down :: [Key]
  -- ^ The keys and mouse buttons held, in the order they were pressed.
  , touch :: Bool
  -- ^ The last press on the page was a finger's, on a phone: it plays without the lock.
  , fingers :: Map Int (Double, Double)
  -- ^ Where each finger that looks around was last, by its number.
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

push :: Double -> RawKind -> Inputs -> Inputs
push t kind s = s{queue = Raw t kind yaw pitch : s.queue}
  where
    (yaw, pitch) = s.looking

-- | A command's binding or touch button goes down or up. A jump that is held already can't be tapped.
command :: Double -> Bool -> Command -> Inputs -> Inputs
command t pressed c s
  | c == TapJump && Act Jump `elem` heldCommands s.bindings s.down = s
  | otherwise = push t (Commanded c pressed) s

commandsGo :: Double -> Bool -> [Command] -> Inputs -> Inputs
commandsGo t pressed cs s = flipfoldl' (command t pressed) s cs

setPlaying :: Double -> Bool -> Inputs -> Inputs
setPlaying t starts s = push t (LockChanged starts) s{mode = if starts then Playing else InMenu, down = [], steering = []}

-- | A key or mouse button went down (or repeats) or up.
keyChanged :: Double -> Bool -> Bool -> Key -> Inputs -> Inputs
keyChanged t pressed isRepeat key s = case s.mode of
  InMenu -> s
  Capturing
    | key == "Escape" -> captured []
    | not pressed -> if key `elem` s.down then captured s.down else s
    | isRepeat -> s
    | otherwise -> s{down = after}
  Playing
    | isRepeat -> s
    | pressed -> commandsGo t True (held after \\ held s.down) s{down = after}
    | otherwise -> commandsGo t False (held s.down \\ held after) s{down = after}
  where
    after = delete key s.down <> [key | pressed]
    held = heldCommands s.bindings
    captured chord = push t (Captured chord) s{mode = InMenu, down = []}

-- | Whether the game uses a key now, so that the browser shouldn't: Space scrolls,
-- mouse 4 goes back.
claims :: Inputs -> Key -> Bool
claims s key = s.mode == Capturing || s.mode == Playing && any (elem key . snd) s.bindings

-- | The mouse or a finger moved by so many pixels.
turn :: Double -> Double -> Double -> Inputs -> Inputs
turn t dx dy s = push t Looked s{looking = turned, queue = earlier}
  where
    (yaw, pitch) = s.looking
    turned = (wrapped (yaw - dx * s.sensitivity), clampTo steepestPitch (pitch - dy * s.sensitivity))
    -- Of consecutive look changes only the last one counts.
    earlier = case s.queue of
      Raw{rawKind = Looked} : rest -> rest
      queue -> queue

-- | A finger moved. A thumb has less room than a mouse.
drag :: Double -> Int -> (Double, Double) -> Inputs -> Inputs
drag t finger at@(x, y) s = case Map.lookup finger s.fingers of
  Just (x0, y0) -> (turn t (3 * (x - x0)) (3 * (y - y0)) s){fingers = Map.insert finger at s.fingers}
  Nothing -> s

-- | The joystick goes in these directions.
steer :: Double -> [Action] -> Inputs -> Inputs
steer t going s = commandsGo t True (map Act (going \\ s.steering)) (commandsGo t False (map Act (s.steering \\ going)) s){steering = going}

-- | Playing by touch. A touch sends mouse events too, which don't count then.
byTouch :: Inputs -> Bool
byTouch s = s.mode == Playing && s.touch

-- * The browser's side

-- | On a phone or not. A PC with a touchscreen has no touch buttons, so a tap there is like a click.
install :: Bool -> IO Input
install phone = do
  ref <- newIORef Inputs{queue = [], looking = (0, 0), sensitivity = 0, bindings = [], mode = InMenu, down = [], touch = False, fingers = Map.empty, steering = []}
  window <- jsg "window"
  document <- jsg "document"
  let
    -- What an event does, from its time, itself and the state before.
    listen target capture names handler = do
      cb <- syncCallback1 $ \e -> do
        t <- eventTime e
        s <- handler t e =<< readIORef ref
        writeIORef ref $! s
      keepForever cb
      forM_ names $ \name -> call_ target "addEventListener" (name :: MisoString, cb, capture :: Bool)
    onWindow = listen window False . pure
    pressing pressed isRepeat code t e s = do
      when (claims s code) $ call_ e "preventDefault" ()
      pure (keyChanged t pressed isRepeat code s)
    key pressed t e s = do
      code <- prop e "code"
      isRepeat <- prop e "repeat"
      pressing pressed isRepeat code t e s
    button pressed t e s
      | byTouch s = pure s
      | otherwise = do
          number <- prop e "button"
          pressing pressed False ("Mouse" <> show (number + 1 :: Int)) t e s
    -- The touch buttons (View) have their command as id.
    touchButton pressed t e s = do
      name <- targetId e
      case readText name of
        Just c -> pure (command t pressed c s)
        Nothing | name == "joystick" -> do
          going <- if pressed then directions e else pure []
          pure (steer t going s)
        Nothing -> pure s
    position e = (,) <$> prop e "clientX" <*> prop e "clientY"
  onWindow "keydown" (key True)
  onWindow "keyup" (key False)
  onWindow "mousedown" (button True)
  onWindow "mouseup" (button False)
  -- The right button can be bound.
  onWindow "contextmenu" $ \_ e s -> s <$ call_ e "preventDefault" ()
  -- Keys released in another window are never seen.
  onWindow "blur" $ \_ _ s -> pure s{down = []}
  onWindow "mousemove" $ \t e s -> do
    (dx, dy) <- movement e
    pure (if s.mode == Playing && not s.touch then turn t dx dy s else s)
  onWindow "pointerdown" $ \t e s -> do
    device <- prop e "pointerType"
    finger <- prop e "pointerId"
    at <- position e
    (width, _) <- windowSize
    -- Fingers that start on the right half look around, also from a button.
    let fingers = if fst at > fromIntegral width / 2 then Map.insert finger at s.fingers else s.fingers
    touchButton True t e s{touch = phone && device == ("touch" :: MisoString), fingers}
  onWindow "pointermove" $ \t e s ->
    if not (byTouch s)
      then pure s
      else do
        name <- targetId e
        if name == "joystick" then touchButton True t e s else drag t <$> prop e "pointerId" <*> position e <*> pure s
  listen window False ["pointerup", "pointercancel"] $ \t e s -> do
    finger <- prop e "pointerId"
    touchButton False t e s{fingers = Map.delete finger s.fingers}
  -- Before miso handles the click, so that the menu opens in the same frame.
  listen window True ["click"] $ \t e s -> do
    name <- targetId e
    pure (if name == "pause" then setPlaying t False s else s)
  listen document False ["pointerlockchange"] $ \t _ s -> do
    isLocked <- pointerLocked
    pure (setPlaying t isLocked s)
  pure (Input ref)

targetId :: JSVal -> IO Text
targetId e = prop (e ! "target") "id"

-- | The way from the joystick's centre to the finger, in eight directions like the keys.
directions :: JSVal -> IO [Action]
directions e = do
  box <- call (e ! "target") "getBoundingClientRect" ()
  let fromCentre at start size = (\x x0 w -> x - x0 - w / 2 :: Double) <$> prop e at <*> prop box start <*> prop box size
  x <- fromCentre "clientX" "left" "width"
  y <- fromCentre "clientY" "top" "height"
  -- Two directions overlap on the diagonals. Near the centre it rests.
  let far d = d > max 10 (0.38 * sqrt (x * x + y * y))
  pure [a | (a, d) <- [(Forward, -y), (Back, y), (StrafeLeft, -x), (StrafeRight, x)], far d]

-- | The event's @timeStamp@, or now when that's broken (Firefox on Wayland gives
-- pointer-locked moves a bogus ~-9.2e15).
eventTime :: JSVal -> IO Double
eventTime e = do
  latest <- now
  t <- timeStamp e
  pure (if not (isNaN t || isInfinite t) && t > 0 && t <= latest + 1000 then t else latest)

pointerLocked :: IO Bool
pointerLocked = not <$> isNull (jsg "document" ! "pointerLockElement")

-- | The events up to a frame's time (ms), oldest first; later ones wait for the next frame.
drain :: Input -> Double -> IO [Raw]
drain (Input ref) t = atomicModifyIORef' ref $ \s ->
  let (later, ready) = partition ((> t) . (.rawTime)) s.queue in (s{queue = later}, reverse ready)

currentLook :: Input -> IO (Double, Double)
currentLook (Input ref) = (.looking) <$> readIORef ref

-- | Sets the mouse sensitivity (radians per pixel) and the bindings.
configure :: Input -> Double -> Bindings -> IO ()
configure (Input ref) sensitivity bindings = modifyIORef' ref (\s -> s{sensitivity, bindings})

-- | Takes the keys held when the first one goes up for a binding, as 'Captured'.
captureKeys :: Input -> IO ()
captureKeys (Input ref) = modifyIORef' ref (\s -> s{mode = Capturing, down = []})

-- | Starts playing: with the pointer locked, or on a touch screen, which has no
-- pointer to lock, in fullscreen.
requestLock :: Input -> IO ()
requestLock (Input ref) = do
  s <- readIORef ref
  if not s.touch
    then lockPointer (Input ref)
    else do
      t <- now
      modifyIORef' ref (setPlaying t True)
      root <- jsg "document" ! "documentElement"
      canFullscreen <- not <$> isUndefined (root ! "requestFullscreen")
      when canFullscreen . (`orElse` pass) $ do
        options <- object ["navigationUI" := ("hide" :: MisoString)]
        forget =<< call root "requestFullscreen" [options]

-- | Asks for raw movement where available. Linux browsers turn
-- @unadjustedMovement@ down, and a retry comes too late, so Linux asks without it.
-- Chromium refuses for 1.25 s after Escape, so a refused lock is asked for again.
-- Without a lock in the end, playing stops before it started.
lockPointer :: Input -> IO ()
lockPointer (Input ref) = do
  page <- body
  linux <- onLinux
  let request options = evaluateWHNF_ =<< await =<< call page "requestPointerLock" options
      raw = request . pure =<< object ["unadjustedMovement" := True]
      attempt = if linux then request [] else raw `orElse` request []
  void . forkIO $ do
    (attempt `orElse` (threadDelay 1300000 >> attempt)) `orElse` pass
    threadDelay 200000
    isLocked <- pointerLocked
    t <- now
    unless isLocked $ modifyIORef' ref (setPlaying t False)

onLinux :: IO Bool
onLinux = do
  let has key name = T.isInfixOf name <$> prop (jsg "navigator") key
  (&&) <$> has "platform" "Linux" <*> (not <$> has "userAgent" "Android")
