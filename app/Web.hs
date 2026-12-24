{-# LANGUAGE CPP #-}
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
  performanceNow,
  windowSize,
  filesIn,
  currentTime,
  movement,
  timeStamp,

  -- * The page
  showNumbers,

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
import Miso.DSL hiding (call, new, (!!))
import Miso.DSL qualified as DSL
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

-- | @performance.now()@, in ms.
performanceNow :: IO Double
performanceNow = jsNow

-- | The page's width and height, in CSS pixels.
windowSize :: IO (Int, Int)
windowSize = (,) <$> jsWidth <*> jsHeight

-- | The files in a folder of the site (listed by web/build-site.sh).
filesIn :: MisoString -> IO [MisoString]
filesIn folder =
  ( do
      response <- await =<< call (jsg "window") "fetch" [folder <> "/list.json"]
      fromJSValUnchecked =<< await =<< call response "json" ()
  )
    `orElse` pure []

-- | The clock of an audio context, in seconds.
currentTime :: JSVal -> IO Double
currentTime = jsCurrentTime

-- | How far a mouse event moved: @movementX@ and @movementY@.
movement :: JSVal -> IO (Double, Double)
movement e = (,) <$> jsMovementX e <*> jsMovementY e

-- | An event's @timeStamp@, in ms.
timeStamp :: JSVal -> IO Double
timeStamp = jsTimeStamp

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

-- | Shows the numbers that change in almost every frame, where the page has their elements:
-- the time, the frames per second, and the GA meter (whether GA is active or cooling down,
-- and how full the bar is, in percent).
showNumbers :: MisoString -> Int -> Bool -> Bool -> Int -> IO ()
showNumbers time fps flying cooling fill = do
  t <- toJSVal time
  jsShowNumbers t fps flying cooling fill

-- What runs in every frame or mouse event is one call from wasm to JS each, as in "Three".
#ifdef wasm32_HOST_ARCH
foreign import javascript unsafe "performance.now()" jsNow :: IO Double
foreign import javascript unsafe "window.innerWidth" jsWidth :: IO Int
foreign import javascript unsafe "window.innerHeight" jsHeight :: IO Int
foreign import javascript unsafe "$1.currentTime" jsCurrentTime :: JSVal -> IO Double
foreign import javascript unsafe "$1.movementX" jsMovementX :: JSVal -> IO Double
foreign import javascript unsafe "$1.movementY" jsMovementY :: JSVal -> IO Double
foreign import javascript unsafe "$1.timeStamp" jsTimeStamp :: JSVal -> IO Double
foreign import javascript unsafe "const show = (id, key, now) => { const e = document.getElementById(id); if (e && e.shown !== now) { e.shown = now; e[key] = now; } }; show('time', 'textContent', $1); show('fps', 'textContent', $2 + ' fps'); show('gameter', 'className', $3 ? 'charge' : $4 ? 'cooldown' : 'ready'); show('gafill', 'style', 'height: ' + $5 + '%');" jsShowNumbers :: JSVal -> Int -> Bool -> Bool -> Int -> IO ()
#else
-- Native builds are only for the editor and the linters.
jsNow :: IO Double
jsNow = pure 0

jsWidth, jsHeight :: IO Int
jsWidth = pure 0
jsHeight = pure 0

jsCurrentTime, jsMovementX, jsMovementY, jsTimeStamp :: JSVal -> IO Double
jsCurrentTime _ = pure 0
jsMovementX _ = pure 0
jsMovementY _ = pure 0
jsTimeStamp _ = pure 0

jsShowNumbers :: JSVal -> Int -> Bool -> Bool -> Int -> IO ()
jsShowNumbers _ _ _ _ _ = pure ()
#endif
