{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

{- | Browser input, turned into timestamped events for the sim (AGENTS.md
section 11): keys and mouse buttons as presses and releases, and pointer-lock
mouse movement as look changes. Times come from the events themselves
(@event.timeStamp@), not from when the game reads them.
-}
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

import Control.Monad (void, when)
import Data.IORef
import Data.Set (Set)
import Data.Set qualified as Set
import Miso.DSL hiding ((!!))
import Miso.FFI.QQ (js)
import Miso.String (MisoString)
import Mparkour.Sim (Action (..), EventKind (..))

data RawKind
  = RawEvent EventKind
  | -- | Shift + F + E: start the run again from the first checkpoint.
    RestartKey
  | LockChanged Bool
  deriving stock (Eq, Show)

{- | An input event: its time (ms, the page's clock), what happened, and the
look direction at that moment.
-}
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
  -- ^ The key codes held now, for the restart chord.
  }

{- | The default bindings (rebindable later): GA is Shift, jump Space, crouch C,
beam left click, move WASD.
-}
keyAction :: MisoString -> Maybe Action
keyAction = \case
  "KeyW" -> Just Forward
  "KeyS" -> Just Back
  "KeyA" -> Just StrafeLeft
  "KeyD" -> Just StrafeRight
  "Space" -> Just Jump
  "KeyC" -> Just Crouch
  "ShiftLeft" -> Just GuardianAngel
  "ShiftRight" -> Just GuardianAngel
  _ -> Nothing

-- | Starts listening.
install :: IO Input
install = do
  input <- Input <$> newIORef [] <*> newIORef (0, 0) <*> newIORef 0.0022 <*> newIORef False <*> newIORef Set.empty
  win <- jsg "window"
  doc <- jsg "document"
  let listen target name handler = do
        cb <- syncCallback1 handler
        void $ target # ("addEventListener" :: MisoString) $ (name :: MisoString, cb)
      key pressed e = do
        isLocked <- readIORef input.locked
        code <- fromJSValUnchecked =<< e ! "code"
        isRepeat <- fromJSValUnchecked =<< e ! "repeat"
        held <- atomicModifyIORef' input.down $ \ks ->
          let ks' = (if pressed then Set.insert else Set.delete) code ks in (ks', ks')
        let chord =
              pressed
                && not isRepeat
                && code `elem` ["KeyF", "KeyE", "ShiftLeft", "ShiftRight"]
                && all (`Set.member` held) ["KeyF", "KeyE"]
                && any (`Set.member` held) ["ShiftLeft", "ShiftRight"]
        case keyAction code of
          Just a | isLocked -> do
            void $ e # ("preventDefault" :: MisoString) $ ()
            when (not isRepeat) $ push input e (RawEvent (if pressed then Press a else Release a))
          _ | code == "KeyR" && pressed && isLocked && not isRepeat -> push input e (RawEvent Respawn)
          _ -> pure ()
        when (chord && isLocked) $ push input e RestartKey
      button pressed e = do
        isLocked <- readIORef input.locked
        b <- fromJSValUnchecked =<< e ! "button"
        when (isLocked && b == (0 :: Int)) $ push input e (RawEvent (if pressed then Press Beam else Release Beam))
  listen win "keydown" (key True)
  listen win "keyup" (key False)
  listen win "mousedown" (button True)
  listen win "mouseup" (button False)
  listen win "mousemove" $ \e -> do
    isLocked <- readIORef input.locked
    when isLocked $ do
      dx <- fromJSValUnchecked =<< e ! "movementX"
      dy <- fromJSValUnchecked =<< e ! "movementY"
      s <- readIORef input.sensitivity
      modifyIORef' input.look $ \(y, p) ->
        (wrap (y - dx * s), max (-limit) (min limit (p - dy * s)))
      t <- eventTime e
      (y, p) <- readIORef input.look
      -- Consecutive look changes collapse into the latest one.
      modifyIORef' input.queue $ \case
        Raw{rawKind = RawEvent Look} : rest -> Raw t (RawEvent Look) y p : rest
        rest -> Raw t (RawEvent Look) y p : rest
  listen doc "pointerlockchange" $ \e -> do
    isLocked <- [js| return document.pointerLockElement !== null; |]
    writeIORef input.locked isLocked
    -- Key-ups can go missing while unfocused.
    writeIORef input.down Set.empty
    push input e (LockChanged isLocked)
  pure input
  where
    limit = 89 * pi / 180
    wrap a
      | a > pi = a - 2 * pi
      | a < -pi = a + 2 * pi
      | otherwise = a

push :: Input -> JSVal -> RawKind -> IO ()
push input e kind = do
  t <- eventTime e
  (y, p) <- readIORef input.look
  modifyIORef' input.queue (Raw t kind y p :)

{- | When the event happened (ms, the page's clock): its @timeStamp@, or now
when that's broken. Firefox on Wayland gives pointer-locked mouse moves a
timeStamp of about -9.2e15 (an unset time): its relative-pointer handler
passes the protocol's microsecond time where GDK's milliseconds are
expected.
-}
eventTime :: JSVal -> IO Double
eventTime e =
  [js|
    const now = performance.now();
    const t = ${e}.timeStamp;
    return (Number.isFinite(t) && t > 0 && t <= now + 1000) ? t : now;
  |]

-- | The events since the last call, oldest first.
drain :: Input -> IO [Raw]
drain input = reverse <$> atomicModifyIORef' input.queue ([],)

-- | The latest look direction (yaw, pitch), for the camera.
currentLook :: Input -> IO (Double, Double)
currentLook input = readIORef input.look

setSensitivity :: Input -> Double -> IO ()
setSensitivity input = writeIORef input.sensitivity

{- | Fullscreen and pointer lock with raw (unadjusted) mouse movement where
the browser has it; the Keyboard Lock API too where there is one (it only
works in fullscreen), so keys like Ctrl+W can't close the tab mid-run. It
leaves Escape out, so one press still leaves fullscreen and pauses.

Fullscreen matters for Firefox: its pointer lock keeps a hidden cursor and
only recenters it near the window's edge, so in a small window fast mouse
movement can stop at the edge for a moment. Entering fullscreen uses up the
click as a user gesture, and Firefox then refuses a lock requested in the
same click; it allows one once the page is fullscreen, so the lock is asked
for again when fullscreen starts. Chrome takes the first request.

Linux browsers have no raw mouse movement and turn @unadjustedMovement@ down
(Firefox since 152), and asking again after that is too late for the click,
so on Linux the lock is asked for without it.
-}
requestLock :: Input -> IO ()
requestLock _ =
  [js|
    const root = document.documentElement;
    const body = document.body;
    const linux = /Linux/.test(navigator.platform) && !/Android/.test(navigator.userAgent);
    const lock = () => {
      if (document.pointerLockElement) return;
      const plain = () => { try { const q = body.requestPointerLock(); if (q && q.catch) q.catch(() => {}); } catch (e) {} };
      if (linux) { plain(); return; }
      try {
        const p = body.requestPointerLock({ unadjustedMovement: true });
        if (p && p.catch) p.catch(plain);
      } catch (e) { plain(); }
    };
    lock();
    if (!document.fullscreenElement && root.requestFullscreen) {
      document.addEventListener("fullscreenchange", () => { if (document.fullscreenElement) lock(); }, { once: true });
      try {
        const f = root.requestFullscreen({ navigationUI: "hide" });
        if (f && f.catch) f.catch(() => {});
      } catch (e) {}
    }
    const keys = ["KeyW", "KeyA", "KeyS", "KeyD", "KeyC", "KeyR", "KeyF", "KeyE", "KeyQ", "KeyT", "KeyN", "Space", "Tab"];
    if (navigator.keyboard && navigator.keyboard.lock) navigator.keyboard.lock(keys).catch(() => {});
  |]

exitLock :: IO ()
exitLock = [js| document.exitPointerLock(); |]
