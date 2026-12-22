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
  requestLock,
  exitLock,
) where

import Control.Monad (unless, void, when)
import Data.IORef
import Data.List (isInfixOf, partition)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Miso.DSL hiding (call, new, (!!))
import Miso.String (MisoString, fromMisoString)
import Mparkour.Sim (Action (..), EventKind (..))
import Web

data RawKind
  = RawEvent EventKind
  | -- | Shift + F + E: start the run again from the first checkpoint.
    RestartKey
  | LockChanged Bool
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
  , down :: IORef (Set MisoString)
  , lockWanted :: IORef Bool
  -- ^ Play was clicked; the pointer isn't locked yet.
  }

-- | The default bindings.
keyAction :: MisoString -> Maybe Action
keyAction = \case
  "KeyW" -> Just Forward
  "KeyS" -> Just Back
  "KeyA" -> Just StrafeLeft
  "KeyD" -> Just StrafeRight
  "Space" -> Just Jump
  "KeyC" -> Just Crouch
  "ShiftLeft" -> Just GA
  "ShiftRight" -> Just GA
  _ -> Nothing

install :: IO Input
install = do
  input <- Input <$> newIORef [] <*> newIORef (0, 0) <*> newIORef 0.0022 <*> newIORef False <*> newIORef Set.empty <*> newIORef False
  win <- jsg "window"
  doc <- jsg "document"
  let listen target name handler = do
        cb <- syncCallback1 handler
        keepForever cb
        call_ target "addEventListener" (name :: MisoString, cb)
      key pressed e = do
        isLocked <- readIORef input.locked
        code <- get e "code"
        isRepeat <- get e "repeat"
        held <- atomicModifyIORef' input.down $ \ks ->
          let ks' = (if pressed then Set.insert else Set.delete) code ks in (ks', ks')
        when isLocked $ do
          -- Space would scroll.
          when (isJust (keyAction code)) $ call_ e "preventDefault" ()
          unless isRepeat $ mapM_ (push input e) (keyEvents pressed code held)
      button pressed e = do
        isLocked <- readIORef input.locked
        b <- get e "button"
        when (isLocked && b == (0 :: Int)) $ push input e (RawEvent (pressOrRelease pressed Beam))
  listen win "keydown" (key True)
  listen win "keyup" (key False)
  listen win "mousedown" (button True)
  listen win "mouseup" (button False)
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
    writeIORef input.down Set.empty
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

pressOrRelease :: Bool -> Action -> EventKind
pressOrRelease pressed = if pressed then Press else Release

-- | What a key press or release (not a repeat) means: an action, R, or the Shift + F + E chord.
keyEvents :: Bool -> MisoString -> Set MisoString -> [RawKind]
keyEvents pressed code held =
  [RawEvent (pressOrRelease pressed a) | Just a <- [keyAction code]]
    ++ [RawEvent Respawn | pressed, code == "KeyR"]
    ++ [RestartKey | pressed, code `elem` ["KeyF", "KeyE", "ShiftLeft", "ShiftRight"], chordHeld]
  where
    chordHeld = all (`Set.member` held) ["KeyF", "KeyE"] && any (`Set.member` held) ["ShiftLeft", "ShiftRight"]

push :: Input -> JSVal -> RawKind -> IO ()
push input e kind = do
  t <- eventTime e
  (y, p) <- readIORef input.look
  modifyIORef' input.queue (Raw t kind y p :)

-- | The event's @timeStamp@, or now when that's broken (Firefox on Wayland gives
-- pointer-locked moves a bogus ~-9.2e15).
eventTime :: JSVal -> IO Double
eventTime e = do
  now <- call (jsg "performance") "now" () >>= fromJSValUnchecked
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
    (forget =<< call keyboard "lock" [lockedKeys]) `orElse` pure ()
  where
    lockedKeys :: [MisoString]
    lockedKeys = ["KeyW", "KeyA", "KeyS", "KeyD", "KeyC", "KeyR", "KeyF", "KeyE", "KeyQ", "KeyT", "KeyN", "Space", "Tab"]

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
