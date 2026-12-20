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
      t <- fromJSValUnchecked =<< e ! "timeStamp"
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
  t <- fromJSValUnchecked =<< e ! "timeStamp"
  (y, p) <- readIORef input.look
  modifyIORef' input.queue (Raw t kind y p :)

-- | The events since the last call, oldest first.
drain :: Input -> IO [Raw]
drain input = reverse <$> atomicModifyIORef' input.queue ([],)

-- | The latest look direction (yaw, pitch), for the camera.
currentLook :: Input -> IO (Double, Double)
currentLook input = readIORef input.look

setSensitivity :: Input -> Double -> IO ()
setSensitivity input = writeIORef input.sensitivity

{- | Pointer lock with raw (unadjusted) mouse movement where the browser has
it; the Keyboard Lock API too where there is one (it only works in
fullscreen), so keys like Ctrl+W can't close the tab mid-run.
-}
requestLock :: Input -> IO ()
requestLock _ =
  [js|
    const body = document.body;
    const plain = () => body.requestPointerLock();
    try {
      const p = body.requestPointerLock({ unadjustedMovement: true });
      if (p && p.catch) p.catch(plain);
    } catch (e) { plain(); }
    if (navigator.keyboard && navigator.keyboard.lock) navigator.keyboard.lock().catch(() => {});
  |]

exitLock :: IO ()
exitLock = [js| document.exitPointerLock(); |]
