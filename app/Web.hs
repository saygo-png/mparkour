{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A few helpers over miso's JS DSL ("Miso.DSL"), so the rest of the app can
talk to browser APIs in Haskell instead of embedded JavaScript.
-}
module Web (
  -- * Objects
  jsg,
  Field (..),
  object,
  new,
  call,
  call_,
  get,
  keepForever,

  -- * Promises and errors
  orElse,
  background,
  forget,
  await,

  -- * Canvas textures
  canvasTexture,
  fillGradient,
) where

import Control.Concurrent (forkIO)
import Control.Exception (try)
import Control.Monad (void)
import Control.Monad.Reader (ask, liftIO, runReaderT)
import Foreign.StablePtr (newStablePtr)
import Miso.Canvas (Canvas, Gradient)
import Miso.DSL hiding (call, jsg, new, (!!))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)
import THREE.CanvasTexture (CanvasTexture (..))
import THREE.Internal qualified as THREE

{- | A global, such as @window@ or @document@. Not miso's 'DSL.jsg', which
looks it up on miso's top-level @global :: JSVal@. GHC's wasm FFI reads a
'JSVal' argument straight out of the closure it is given, as if it were the
evaluated 'JSVal' constructor. At -O2, where GHC already knows @global@ is
evaluated, it can pass the top-level @global@ closure itself, which after
evaluation is only an indirection to the value. Once the garbage collector
has moved the value, the FFI reads a garbage handle from it (the game froze
right after Play). A handle from an @IO@ import is never a top-level
closure.
-}
jsg :: MisoString -> IO JSVal
jsg name = do
  g <- globalThis
  g ! name

#ifdef wasm32_HOST_ARCH
foreign import javascript unsafe "return globalThis" globalThis :: IO JSVal
#else
-- Native builds (for HLS and the linters) never run the app.
globalThis :: IO JSVal
globalThis = pure DSL.global
#endif

-- | One field of a JS object literal: @\"opacity\" := 0.8@.
data Field = forall a. (ToJSVal a) => MisoString := a

infix 0 :=

-- | A plain JS object from its fields.
object :: [Field] -> IO Object
object fields = do
  o <- create
  mapM_ (\(k := v) -> setField o k v) fields
  pure o

-- | @new globalThis[name](...args)@, for browser classes.
new :: (ToArgs args) => MisoString -> args -> IO JSVal
new name args = do
  constr <- jsg name
  DSL.new constr args

-- | A method call.
call :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO JSVal
call o name = o # name

-- | A method call for its effect.
call_ :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO ()
call_ o name args = void (call o name args)

-- | A field, converted.
get :: (ToObject o, FromJSVal a) => o -> MisoString -> IO a
get o k = fromJSValUnchecked =<< o ! k

{- | Keeps a handle alive for as long as the page runs, for callbacks given
to the browser for good, like event listeners. A Haskell callback is freed
once its handle is garbage collected, even while the browser still holds
it; when the browser calls it after that, it runs whatever has taken its
place, and the game crashes.
-}
keepForever :: JSVal -> IO ()
keepForever = void . newStablePtr

{- | Runs the first action; if it throws a JS exception, runs the second. For
browser APIs that throw where they aren't supported.
-}
orElse :: IO a -> IO a -> IO a
orElse a b = either (\(_ :: JSException) -> b) pure =<< try a

{- | Runs an action in its own thread, ignoring JS exceptions: for chains of
promises ('await'), which would otherwise hold up the caller.
-}
background :: IO () -> IO ()
background act = void (forkIO (act `orElse` pure ()))

{- | Waits for a promise in the background and ignores how it ends. Many browser
APIs return a promise that rejects when they refuse (pointer lock,
fullscreen), which would otherwise be logged as an unhandled rejection.
-}
forget :: JSVal -> IO ()
forget p = background (void (await p))

-- | A three.js texture drawn once on a 2D canvas of the given size, with miso's canvas DSL.
canvasTexture :: Int -> Int -> Canvas () -> IO CanvasTexture
canvasTexture w h draw = do
  canvas <- call (jsg "document") "createElement" ("canvas" :: MisoString)
  setField canvas "width" w
  setField canvas "height" h
  ctx <- call canvas "getContext" ("2d" :: MisoString)
  runReaderT draw ctx
  THREE.new CanvasTexture "CanvasTexture" [canvas]

{- | Fills with a gradient from now on. (miso 1.14's @fillStyle@ sets the style
to a one-element array, which the browser reads as a string: that works for
colours but not for gradients.)
-}
fillGradient :: Gradient -> Canvas ()
fillGradient g = do
  ctx <- ask
  liftIO (setField ctx "fillStyle" g)
