{-# LANGUAGE OverloadedStrings #-}

-- | Helpers over miso's JS DSL for browser APIs.
module Web (
  -- * Objects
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

  -- * Event handlers
  onClick,
  onInput,

  -- * Canvas textures
  canvasTexture,
  fillGradient,
) where

import Control.Concurrent (forkIO)
import Control.Exception (try)
import Control.Monad (void, (<=<))
import Control.Monad.Reader (ask, liftIO, runReaderT)
import Foreign.StablePtr (newStablePtr)
import Miso (Attribute (On), DOMRef)
import Miso.Canvas (Canvas, Gradient)
import Miso.DSL hiding (call, new, (!!))
import Miso.DSL qualified as DSL
import Miso.Event (at, on)
import Miso.String (MisoString)
import Three (CanvasTexture (..))
import Three qualified

-- | One field of a JS object literal: @\"opacity\" := 0.8@.
data Field = forall a. (ToJSVal a) => MisoString := a

infix 0 :=

object :: [Field] -> IO Object
object fields = do
  o <- create
  mapM_ (\(k := v) -> setField o k v) fields
  pure o

-- | @new globalThis[name](...args)@.
new :: (ToArgs args) => MisoString -> args -> IO JSVal
new name args = do
  constr <- jsg name
  DSL.new constr args

call :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO JSVal
call o name = o # name

call_ :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO ()
call_ o name args = void (call o name args)

get :: (ToObject o, FromJSVal a) => o -> MisoString -> IO a
get o k = fromJSValUnchecked =<< o ! k

-- | Keeps a callback handle alive for the page's lifetime (event listeners):
-- a garbage-collected handle would run something else when the browser calls it.
keepForever :: JSVal -> IO ()
keepForever = void . newStablePtr

-- | Runs the first action; on a JS exception, the second.
orElse :: IO a -> IO a -> IO a
orElse a b = either (\(_ :: JSException) -> b) pure =<< try a

-- | Runs an action in its own thread, ignoring JS exceptions (for 'await' chains).
background :: IO () -> IO ()
background act = void (forkIO (act `orElse` pure ()))

-- | Waits for a promise in the background and ignores how it ends (avoids
-- unhandled rejections from pointer lock and fullscreen).
forget :: JSVal -> IO ()
forget p = background (void (await p))

-- | Like miso's @onClick@ and @onInput@. Those copy every property of the event
-- or the element, and Firefox warns about the deprecated ones.
onClick :: action -> Attribute model action
onClick = onEvent "click" . const . pure

onInput :: (MisoString -> action) -> Attribute model action
onInput f = onEvent "input" (\el -> f <$> get el "value")

-- | Runs the handler with the element, right in the event callback: a render
-- before it would reset a slider's value. Decodes only the element's (empty)
-- @data-@ attributes.
onEvent :: MisoString -> (DOMRef -> IO action) -> Attribute model action
onEvent name handler = On $ \model sink tree logLevel events ->
  case on name (at ["target", "dataset"] (const (pure ()))) (\() _ el -> el) of
    On listen -> listen model (sink <=< handler) tree logLevel events
    _ -> pure ()

-- | A three.js texture drawn once on a 2D canvas.
canvasTexture :: Int -> Int -> Canvas () -> IO CanvasTexture
canvasTexture w h draw = do
  canvas <- call (jsg "document") "createElement" ("canvas" :: MisoString)
  setField canvas "width" w
  setField canvas "height" h
  ctx <- call canvas "getContext" ("2d" :: MisoString)
  runReaderT draw ctx
  Three.new CanvasTexture "CanvasTexture" [canvas]

-- | Fills with a gradient from now on (miso 1.14's @fillStyle@ breaks gradients).
fillGradient :: Gradient -> Canvas ()
fillGradient g = do
  ctx <- ask
  liftIO (setField ctx "fillStyle" g)
