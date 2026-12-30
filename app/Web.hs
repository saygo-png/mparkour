{-# LANGUAGE CPP #-}

-- | What every module of the app uses: helpers over miso's JS DSL for browser APIs, and the
-- common part of base.
module Web (module Web, module X) where

import Control.Concurrent as X (forkIO, threadDelay)
import Control.Exception (try)
import Control.Exception as X (evaluate)
import Control.Monad.Reader (ask, liftIO, runReaderT)
import Data.IORef as X
import Foreign.StablePtr (newStablePtr)
import Miso.Canvas (Canvas, Gradient)
import Miso.DSL hiding (call, new, (!!))
import Miso.DSL as X (Function (..), JSVal, ToArgs, ToJSVal, ToObject, await, fromJSValUnchecked, isNull, isUndefined, jsg, setField, toJSVal, (!))
import Miso.DSL qualified as DSL
import Miso.String as X (MisoString, fromMisoString, ms)
import Mparkour.Prelude as X
import Three qualified

-- | One field of a JS object literal: @\"opacity\" := 0.8@.
data Field = forall a. (ToJSVal a) => MisoString := a

infix 6 :=

object :: [Field] -> IO Object
object fields = do
  o <- create
  mapM_ (\(k := v) -> setField o k v) fields
  pure o

-- | The page's width and height, in CSS pixels.
windowSize :: IO (Int, Int)
windowSize = (,) <$> innerWidth <*> innerHeight

-- | How far a mouse event moved: @movementX@ and @movementY@.
movement :: JSVal -> IO (Double, Double)
movement e = (,) <$> movementX e <*> movementY e

-- | Fetches a file of the site, with options: its response.
fetch :: MisoString -> [Field] -> IO JSVal
fetch path options = await =<< call (jsg "window") "fetch" . (path,) =<< object options

-- | What is in a response, as @"text"@, @"json"@, @"blob"@ or @"arrayBuffer"@.
contents :: JSVal -> MisoString -> IO JSVal
contents response kind = await =<< call response kind ()

-- | A text as gzip in base64, and back. Ours come out about a third as long.
compressed, decompressed :: MisoString -> IO MisoString
compressed text = do
  bytes <- (`contents` "arrayBuffer") =<< streamed "CompressionStream" =<< toJSVal text
  fromJSValUnchecked =<< (\array -> call array "toBase64" ()) =<< newJS "Uint8Array" [bytes]
decompressed text = do
  bytes <- call (jsg "Uint8Array") "fromBase64" [text]
  fromJSValUnchecked =<< (`contents` "text") =<< streamed "DecompressionStream" bytes

-- | A response with what one of the browser's compression streams makes of a text or bytes.
streamed :: MisoString -> JSVal -> IO JSVal
streamed kind content = do
  stream <- (\blob -> call blob "stream" ()) =<< newJS "Blob" [[content]]
  zipper <- newJS kind ["gzip" :: MisoString]
  zipped <- call stream "pipeThrough" [zipper]
  newJS "Response" [zipped]

-- | The files in a folder of the site (listed by web/build-site.sh).
filesIn :: MisoString -> IO [MisoString]
filesIn folder = (fetch (folder <> "/list.json") [] >>= (`contents` "json") >>= fromJSValUnchecked) `orElse` pure []

-- | The page's @<body>@.
body :: IO JSVal
body = jsg "document" ! "body"

-- | @new globalThis[name](...args)@.
newJS :: (ToArgs args) => MisoString -> args -> IO JSVal
newJS name args = jsg name >>= (`DSL.new` args)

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
canvasTexture :: Int -> Int -> Canvas () -> IO Three.Texture
canvasTexture w h draw = do
  canvas <- newCanvas
  setField canvas "width" w
  setField canvas "height" h
  runReaderT draw =<< call canvas "getContext" ("2d" :: MisoString)
  Three.new "CanvasTexture" [canvas]

-- | The date and time here, like 2026-12-31 23:59.
dateNow :: IO String
dateNow = do
  date <- newJS "Date" ()
  -- Swedish dates are written like that, with the seconds after it.
  take 16 <$> (fromJSValUnchecked =<< call date "toLocaleString" ["sv" :: MisoString])

newCanvas :: IO JSVal
newCanvas = call (jsg "document") "createElement" ("canvas" :: MisoString)

-- | Fills with a gradient from now on (miso 1.14's @fillStyle@ breaks gradients).
fillGradient :: Gradient -> Canvas ()
fillGradient g = ask >>= \ctx -> liftIO (setField ctx "fillStyle" g)

-- | Shows the numbers that change in almost every frame, where the page has their elements:
-- the time, the frames per second, and the GA meter (whether GA is active or cooling down,
-- and how full the bar is, in percent).
showNumbers :: MisoString -> Int -> Bool -> Bool -> Int -> IO ()
showNumbers time fps flying cooling fill = toJSVal time >>= \t -> jsShowNumbers t fps flying cooling fill

-- What runs in every frame or mouse event is one call from wasm to JS each, as in "Three".
{- FOURMOLU_DISABLE -}
#ifdef wasm32_HOST_ARCH
#define JS(code, name, type) foreign import javascript unsafe code name :: type
#else
-- Native builds are only for the editor and the linters.
#define JS(code, name, type) ;name :: type; name = error "This only runs in the browser."
#endif
JS("window.innerWidth", innerWidth, IO Int)
JS("window.innerHeight", innerHeight, IO Int)
JS("$1.currentTime", currentTime, JSVal -> IO Double)
JS("$1.movementX", movementX, JSVal -> IO Double)
JS("$1.movementY", movementY, JSVal -> IO Double)
JS("$1.timeStamp", timeStamp, JSVal -> IO Double)
JS("const show = (id, key, now) => { const e = document.getElementById(id); if (e && e.shown !== now) { e.shown = now; e[key] = now; } }; show('time', 'textContent', $1); show('fps', 'textContent', $2 + ' fps'); show('gameter', 'className', $3 ? 'charge' : $4 ? 'cooldown' : 'ready'); show('gafill', 'style', 'height: ' + $5 + '%');", jsShowNumbers, JSVal -> Int -> Bool -> Bool -> Int -> IO ())
