{-# LANGUAGE OverloadedStrings #-}

{- | A few helpers over miso's JS DSL ("Miso.DSL"), so the rest of the app can
talk to browser APIs in Haskell instead of embedded JavaScript.
-}
module Web (
  -- * Objects
  Field (..),
  object,
  new,
  three,
  call,
  call_,
  get,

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
import Miso.Canvas (Canvas, Gradient)
import Miso.DSL hiding (call, new, (!!))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)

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

-- | @new THREE[name](...args)@.
three :: (ToArgs args) => MisoString -> args -> IO JSVal
three name args = do
  constr <- jsg "THREE" ! name
  DSL.new constr args

-- | A method call.
call :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO JSVal
call o name = (o # name)

-- | A method call for its effect.
call_ :: (ToObject o, ToArgs args) => o -> MisoString -> args -> IO ()
call_ o name args = void (call o name args)

-- | A field, converted.
get :: (ToObject o, FromJSVal a) => o -> MisoString -> IO a
get o k = fromJSValUnchecked =<< o ! k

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
canvasTexture :: Int -> Int -> Canvas () -> IO JSVal
canvasTexture w h draw = do
  canvas <- call (jsg "document") "createElement" ("canvas" :: MisoString)
  setField canvas "width" w
  setField canvas "height" h
  ctx <- call canvas "getContext" ("2d" :: MisoString)
  runReaderT draw ctx
  three "CanvasTexture" [canvas]

{- | Fills with a gradient from now on. (miso 1.14's @fillStyle@ sets the style
to a one-element array, which the browser reads as a string: that works for
colours but not for gradients.)
-}
fillGradient :: Gradient -> Canvas ()
fillGradient g = do
  ctx <- ask
  liftIO (setField ctx "fillStyle" g)
