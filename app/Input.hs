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
  setSensitivity,
  setBindings,
  captureKeys,
  requestLock,
  exitLock,
) where

import Control.Monad (unless, void, when)
import Data.IORef
import Data.List (delete, isInfixOf, isPrefixOf, partition, (\\))
import Miso.DSL hiding (call, new, (!!))
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings
import Mparkour.Sim (EventKind (..))
import Web

data RawKind
  = RawEvent EventKind
  | -- | Start the run again from the first checkpoint.
    Restarted
  | LockChanged Bool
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

data Input = Input
  { queue :: IORef [Raw]
  -- ^ Newest first.
  , look :: IORef (Double, Double)
  , sensitivity :: IORef Double
  -- ^ Radians per pixel of mouse movement.
  , locked :: IORef Bool
  , bindings :: IORef Bindings
  , down :: IORef [Key]
  -- ^ The keys and mouse buttons held, in the order they were pressed.
  , capturing :: IORef Bool
  -- ^ The next keys are for a binding, not for the game.
  , lockWanted :: IORef Bool
  -- ^ Play was clicked; the pointer isn't locked yet.
  }

install :: IO Input
install = do
  input <- Input <$> newIORef [] <*> newIORef (0, 0) <*> newIORef 0.0022 <*> newIORef False <*> newIORef defaultBindings <*> newIORef [] <*> newIORef False <*> newIORef False
  win <- jsg "window"
  doc <- jsg "document"
  let listen target name handler = do
        cb <- syncCallback1 handler
        keepForever cb
        call_ target "addEventListener" (name :: MisoString, cb)
      key pressed e = do
        code <- fromMisoString <$> get e "code"
        isRepeat <- get e "repeat"
        keyChanged input e pressed isRepeat code
      button pressed e = do
        b <- get e "button"
        keyChanged input e pressed False ("Mouse" <> show (b + 1 :: Int))
  listen win "keydown" (key True)
  listen win "keyup" (key False)
  listen win "mousedown" (button True)
  listen win "mouseup" (button False)
  -- The right button can be bound.
  listen win "contextmenu" $ \e -> call_ e "preventDefault" ()
  -- Keys released in another window are never seen.
  listen win "blur" $ \_ -> writeIORef input.down []
  listen win "mousemove" $ \e -> do
    isLocked <- readIORef input.locked
    when isLocked $ do
      dx <- get e "movementX"
      dy <- get e "movementY"
      s <- readIORef input.sensitivity
      (y, p) <- atomicModifyIORef' input.look $ \(y, p) ->
        let turned = (wrap (y - dx * s), max (-limit) (min limit (p - dy * s))) in (turned, turned)
      t <- eventTime e
      -- Collapse consecutive look changes.
      modifyIORef' input.queue $ \case
        Raw{rawKind = RawEvent Look} : rest -> Raw t (RawEvent Look) y p : rest
        rest -> Raw t (RawEvent Look) y p : rest
  listen doc "pointerlockchange" $ \e -> do
    isLocked <- pointerLocked
    writeIORef input.locked isLocked
    when isLocked $ writeIORef input.lockWanted False
    writeIORef input.down []
    push input e (LockChanged isLocked)
  listen doc "fullscreenchange" $ \_ -> do
    fullscreen <- isFullscreen
    wanted <- readIORef input.lockWanted
    when (fullscreen && wanted) lockPointer
  pure input
  where
    limit = 89 * pi / 180
    wrap a
      | a > pi = a - 2 * pi
      | a < -pi = a + 2 * pi
      | otherwise = a

-- | A key or mouse button went down (or repeats) or up.
keyChanged :: Input -> JSVal -> Bool -> Bool -> Key -> IO ()
keyChanged input e pressed isRepeat key = do
  capturing <- readIORef input.capturing
  isLocked <- readIORef input.locked
  bindings <- readIORef input.bindings
  before <- readIORef input.down
  let after = delete key before <> [key | pressed]
      captured chord = do
        writeIORef input.capturing False
        writeIORef input.down []
        push input e (Captured chord)
      commands = heldCommands bindings
      changed = if pressed then commands after \\ commands before else commands before \\ commands after
  -- Keys do things in browsers: Space scrolls, mouse 4 goes back.
  when (capturing || isLocked && any (elem key . snd) bindings) $ call_ e "preventDefault" ()
  if
    | capturing && key == "Escape" -> captured []
    | capturing && not pressed -> when (key `elem` before) (captured before)
    | isRepeat || not (capturing || isLocked) -> pure ()
    | otherwise -> do
        writeIORef input.down after
        unless capturing $ mapM_ (push input e) (concatMap rawKinds changed)
  where
    rawKinds = \case
      Act a -> [RawEvent ((if pressed then Press else Release) a)]
      BackToCheckpoint -> [RawEvent Respawn | pressed]
      RestartRun -> [Restarted | pressed]

push :: Input -> JSVal -> RawKind -> IO ()
push input e kind = do
  t <- eventTime e
  (y, p) <- readIORef input.look
  modifyIORef' input.queue (Raw t kind y p :)

-- | The event's @timeStamp@, or now when that's broken (Firefox on Wayland gives
-- pointer-locked moves a bogus ~-9.2e15).
eventTime :: JSVal -> IO Double
eventTime e = do
  now <- Web.performanceNow
  t <- get e "timeStamp"
  pure (if not (isNaN t || isInfinite t) && t > 0 && t <= now + 1000 then t else now)

pointerLocked :: IO Bool
pointerLocked = not <$> isNull (jsg "document" ! "pointerLockElement")

-- | The events up to a frame's time (ms), oldest first; later ones wait for the next frame.
drain :: Input -> Double -> IO [Raw]
drain input t = reverse <$> atomicModifyIORef' input.queue (partition ((> t) . (.rawTime)))

currentLook :: Input -> IO (Double, Double)
currentLook input = readIORef input.look

setSensitivity :: Input -> Double -> IO ()
setSensitivity input = writeIORef input.sensitivity

setBindings :: Input -> Bindings -> IO ()
setBindings input = writeIORef input.bindings

-- | Takes the next keys for a binding: every key held when the first one goes
-- up. 'Captured' tells which.
captureKeys :: Input -> IO ()
captureKeys input = writeIORef input.down [] >> writeIORef input.capturing True

-- | Fullscreen, pointer lock (raw movement where available) and keyboard lock
-- (so Ctrl+W can't close the tab; Escape stays free).
--
-- Firefox stops fast mouse movement at the window edge unless fullscreen, and
-- refuses a lock in the same click as the fullscreen request, so the lock is
-- asked for again once fullscreen starts. Linux browsers turn
-- @unadjustedMovement@ down, and a retry comes too late, so Linux asks without it.
requestLock :: Input -> IO ()
requestLock input = do
  writeIORef input.lockWanted True
  lockPointer
  doc <- jsg "document"
  root <- doc ! "documentElement"
  fullscreen <- isFullscreen
  canFullscreen <- not <$> isUndefined (root ! "requestFullscreen")
  when (not fullscreen && canFullscreen) $
    (forget =<< call root "requestFullscreen" . (: []) =<< object ["navigationUI" := ("hide" :: MisoString)]) `orElse` pure ()
  keyboard <- jsg "navigator" ! "keyboard"
  hasKeyboardLock <- not <$> isUndefined keyboard
  when hasKeyboardLock $
    (forget =<< call keyboard "lock" . (: []) . lockedKeys =<< readIORef input.bindings) `orElse` pure ()
  where
    lockedKeys :: Bindings -> [MisoString]
    lockedKeys b = ["KeyW", "KeyT", "KeyN", "KeyQ", "Tab"] <> [ms key | (_, chord) <- b, key <- chord, not ("Mouse" `isPrefixOf` key)]

lockPointer :: IO ()
lockPointer = do
  body <- jsg "document" ! "body"
  linux <- onLinux
  let plain = (forget =<< call body "requestPointerLock" ()) `orElse` pure ()
      raw = do
        p <- call body "requestPointerLock" . (: []) =<< object ["unadjustedMovement" := True]
        background (void (await p) `orElse` plain)
  isLocked <- pointerLocked
  unless isLocked $ if linux then plain else raw `orElse` plain

isFullscreen :: IO Bool
isFullscreen = not <$> isNull (jsg "document" ! "fullscreenElement")

onLinux :: IO Bool
onLinux = do
  platform <- fromMisoString <$> get (jsg "navigator") "platform"
  agent <- fromMisoString <$> get (jsg "navigator") "userAgent"
  pure ("Linux" `isInfixOf` platform && not ("Android" `isInfixOf` (agent :: String)))

exitLock :: IO ()
exitLock = call_ (jsg "document") "exitPointerLock" ()
