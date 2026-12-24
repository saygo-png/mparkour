{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim.
--
-- The courses are the TrenchBroom maps in @maps/@. Under @nix run .#dev@ the one being
-- played is reloaded when it changes.
--
-- Each frame is a message to 'update', which moves the "Model" on to the frame's time and draws
-- the state interpolated between the last two ticks.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, join, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List.NonEmpty (nonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Input (Input)
import Input qualified
import Miso (Component, Effect, Phase (BUBBLE), Sub, Topic, component, defaultEvents, getContext, modifyContext, publish, put, startAppWithContext, subscribe, sync, sync_, topic, (+>))
import Miso qualified
import Miso.DSL (Function (..), asyncCallback, asyncCallback1, cancelAnimationFrame, freeFunction, fromJSValUnchecked, jsg, requestAnimationFrame, setField, (!))
import Miso.Html.Element (canvas_, div_)
import Miso.Html.Property (id_)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Miso.Subscription.Util (createSub)
import Model
import Mparkour.Config (tickDt)
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Scheme (colourOf, toHex)
import Mparkour.Sim
import Render qualified
import Sound qualified
import Storage (Options (..), same, schemeOf)
import Storage qualified
import System.Random (mkStdGen)
import View
import Web qualified

-- | What the parts of the page share: miso's context. No part uses it in its view, so
-- changing it draws nothing. A part shows a new game once it is told to 'Refresh'.
data World = World
  { now :: Model
  , told :: Model
  -- ^ The game when the page and the browser were last told about it.
  , sounds :: [Sound.Sound]
  -- ^ To play with the next frame.
  , scene :: Maybe Render.Scene3D
  -- ^ Once the canvas is there.
  }

-- | For miso: whether views have to change with it. They never do.
instance Eq World where
  _ == _ = True

-- | What the browser gives the game: the input and the sound.
data Devices = Devices {input :: Input, audio :: Sound.Audio}

-- | Miso may take several messages at once, all with the context from before them. So the
-- game is only moved on inside of 'modifyContext', and shown by later messages.
--
-- Drawing the page keeps miso busy until the next frame, whose message then waits behind what is
-- left of this one. So the page is only drawn after the newest frame.
update :: Devices -> Part -> Msg -> Effect World () Screen Msg
update devices part = \case
  Mounted -> subscribe (refreshOf part) (\() -> Refresh) (const Refresh)
  Refresh -> getContext >>= put . screenOf part . (.now)
  Frame t raws camera -> do
    modifyContext $ \w -> let (m, new) = nextFrame t raws camera w.now in w{now = m, sounds = w.sounds <> new}
    sync (pure (Draw t))
  Draw t -> do
    w <- getContext
    -- Not for a frame that only did what was planned, nor for one that already has a later one.
    if w.now.lastFrame == Just t
      then sync (Drawn t <$> draw devices w) >> modifyContext (\w' -> w'{sounds = []})
      else sync (pure Tell)
  Drawn t drawMs -> do
    w <- getContext
    modifyContext (\w' -> w'{now = w'.now{drawMs}})
    when (w.now.lastFrame == Just t) (refresh w)
  Tell -> getContext >>= refresh
  NewCanvas scheme dom -> do
    w <- getContext
    sync (mapM_ Render.close w.scene >> NewScene <$> Render.setup (colourOf scheme) dom)
  NewScene scene -> modifyContext (\w -> w{scene = Just scene})
  Play f -> do
    w <- getContext
    sync_ (Sound.resume devices.audio >> Sound.setVolume devices.audio w.now.options.volume >> Input.requestLock devices.input)
    sync (changed devices (\m -> m{page = Starting, planned = [id, f]}))
  Change f -> sync (changed devices f)
  Changed t raws f -> modifyContext (\w -> w{now = respond t raws f w.now}) >> sync (pure Tell)
  where
    refresh w = do
      sync_ (remember devices w.told w.now >> mapM_ (\p -> publish (refreshOf p) ()) (stale w))
      modifyContext (\w' -> w'{told = w.now})

-- | A change of the game, with the input until now.
changed :: Devices -> (Model -> Model) -> IO Msg
changed devices f = do
  t <- Web.performanceNow
  raws <- Input.drain devices.input t
  pure (Changed t raws f)

-- | Tells a part of the page to show the game as it is now.
refreshOf :: Part -> Topic ()
refreshOf = topic . ms . show

-- | The parts of the page to refresh. Miso draws one in a frame and the game waits for it, so
-- while playing it is one: the others are hidden, and the live numbers can skip a frame.
stale :: World -> [Part]
stale w
  | w.now.playing && w.told.playing = [if differs Hud then Hud else Live]
  | w.now.playing /= w.told.playing = [minBound ..]
  | otherwise = filter differs [minBound ..]
  where
    differs part = screenOf part w.told /= screenOf part w.now

-- | The browser's frames and pointer lock, as messages. Miso's own 'Miso.rAFSub' has a
-- synchronous callback, which leaves miso's thread asleep unless it is drawing the page.
browser :: Devices -> Sub Screen Msg
browser devices sink = createSub acquire release sink
  where
    acquire = do
      next <- newIORef (pure 0)
      queued <- newIORef 0
      onFrame <- asyncCallback1 $ \time -> do
        writeIORef queued =<< join (readIORef next)
        t <- fromJSValUnchecked time
        sink =<< Frame t <$> Input.drain devices.input t <*> Input.currentLook devices.input
      writeIORef next (requestAnimationFrame onFrame)
      writeIORef queued =<< requestAnimationFrame onFrame
      -- After the listener in "Input".
      onLock <- asyncCallback (sink =<< changed devices id)
      Web.call_ (jsg "document") "addEventListener" ("pointerlockchange" :: MisoString, onLock)
      pure (onFrame, queued, onLock)
    release (onFrame, queued, onLock) = do
      cancelAnimationFrame =<< readIORef queued
      Web.call_ (jsg "document") "removeEventListener" ("pointerlockchange" :: MisoString, onLock)
      mapM_ (freeFunction . Function) [onFrame, onLock]

-- | Shows and plays the game as it is now. How long the drawing took, in ms.
draw :: Devices -> World -> IO Double
draw devices w = do
  mapM_ (Sound.play devices.audio) w.sounds
  Sound.setGa devices.audio (if m.playing then chargeOf . (.gaTime) <$> m.cur.ga else Nothing)
  Sound.setGlide devices.audio (m.playing && gliding m.cur)
  start <- Web.performanceNow
  mapM_ (`Render.draw` frame m) w.scene
  subtract start <$> Web.performanceNow
  where
    m = w.now

-- | Brings what the browser remembers and does up to date with a change of the game.
remember :: Devices -> Model -> Model -> IO ()
remember devices before m = do
  unless (m.options `same` before.options) $ applyOptions devices.input m.options >> Sound.setVolume devices.audio m.options.volume >> Storage.saveOptions m.options
  unless (m.maps `same` before.maps) $ forM_ (Map.lookup m.mapName m.maps) $ \g -> Storage.saveRuns g.file g.runs
  when (m.bestScore /= before.bestScore) $ Storage.saveBest m.bestScore
  when (m.page /= before.page) $ case m.page of
    Rebinding _ -> Input.captureKeys devices.input
    _other -> pure ()

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.configure input (o.sensitivity / 1000) o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> Web.call_ style "setProperty" (ms ("--" <> map toLower (show role)), ms (toHex colour))

-- | A part of the page, with its parts.
pagePart :: Devices -> Model -> Part -> Component World () Screen Msg
pagePart devices start part = (component (screenOf part start) (update devices part) view){Miso.mount = Just Mounted}
  where
    view screen
      | part == Backdrop = div_ [] [canvas (schemeOf screen.game.options)]
      | otherwise = viewPart (\inner -> ms (show inner) +> pagePart devices start inner) screen
    -- With a key, so that another scheme gets a new canvas with a new scene.
    canvas scheme = canvas_ [id_ "view", Miso.key_ (ms (show scheme)), Miso.onCreatedWith (NewCanvas scheme)] []

frame :: Model -> Render.Frame
frame m =
  Render.Frame
    { level = m.course.level
    , levelNumber = m.course.number
    , -- Respawns jump; the rest is interpolated.
      eye = if norm (eyePos m.cur - eyePos m.prev) > 3 then eyePos m.cur else lerpV (eyePos m.prev) (eyePos m.cur) m.alpha
    , view = if m.playing then look m.camYaw m.camPitch else look m.cur.yaw m.cur.pitch
    , crystals = activeCrystals (levelOf m) m.cur
    , target = maybe (gaTarget (levelOf m) m.cur) (Just . (.gaGoal)) m.cur.ga
    , beamed = fst <$> m.cur.beam
    , checkpoint = m.cur.checkpoint
    , collected = m.cur.collected
    , sinceGa = (.gaTime) <$> m.cur.ga
    , bhop = (\(ground, at) -> (ground, (fromIntegral (m.simTick - at) - 1 + m.alpha) * tickDt)) <$> m.bhop
    , bhopStored = m.cur.bhopStored
    , gaReady = isNothing m.cur.ga && m.cur.cooldown <= 0 && hasUse m.cur
    , noise = m.options.noise
    , rain = m.options.rain
    }
  where
    lerpV a b t = a + t *^ (b - a)

main :: IO ()
main = do
  files <- Web.filesIn "maps"
  loaded <- sequence <$> mapM loadMap (filter (".map" `Miso.String.isSuffixOf`) files)
  case loaded of
    Left err -> failure err
    Right maps | Just gameMaps <- nonEmpty (map (.gameMap) maps) -> do
      Render.installShaders
      input <- Input.install
      audio <- Sound.new
      phone <- flip Web.get "matches" =<< Web.call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
      options <- Storage.loadOptions (Storage.defaultOptions phone)
      applyOptions input options
      bestScore <- fromMaybe 0 <$> Storage.loadBest
      seed <- mkStdGen . fromInteger . round <$> (fromJSValUnchecked =<< Web.call (jsg "Date") "now" () :: IO Double)
      let start = initialModel gameMaps phone options seed bestScore
      let devices = Devices{input, audio}
          page = pagePart devices start WholePage
      startAppWithContext
        (Map.insert "input" BUBBLE defaultEvents)
        World{now = start, told = start, sounds = [], scene = Nothing}
        page{Miso.subs = browser devices : [watchMaps (Map.fromList [(l.gameMap.file, l.source) | l <- maps]) | any (.dev) maps]}
    _none -> failure "The site has no maps."
  where
    failure (msg :: MisoString) = do
      body <- jsg "document" ! ("body" :: MisoString)
      setField body "textContent" msg

data Loaded = Loaded
  { gameMap :: GameMap
  , source :: MisoString
  , dev :: Bool
  -- ^ Served for development.
  }

-- | Loads one of the files in @maps/@, or says why it can't.
loadMap :: MisoString -> IO (Either MisoString Loaded)
loadMap file = do
  fetched <- fetchMap file
  picture <- pictureUrl
  runs <- Storage.loadRuns file
  pure $ case fetched of
    Nothing -> Left ("Couldn't load " <> file <> ".")
    Just (source, dev) -> case parseMap (fromMisoString source) of
      Left err -> Left (file <> ": " <> ms err)
      Right mapLevel -> Right Loaded{gameMap = GameMap{file, mapLevel, picture, runs}, source, dev}
  where
    -- Fetched, because the single HTML file of the game has its files behind @fetch@.
    pictureUrl = do
      response <- Web.await =<< Web.call (jsg "window") "fetch" ["maps/" <> Miso.String.dropEnd 4 file <> ".webp"]
      blob <- Web.await =<< Web.call response "blob" ()
      fromJSValUnchecked =<< Web.call (jsg "URL") "createObjectURL" [blob]

-- | A map's text, and whether the server marked it as served for development.
fetchMap :: MisoString -> IO (Maybe (MisoString, Bool))
fetchMap file = (`Web.orElse` pure Nothing) $ do
  options <- Web.object ["cache" Web.:= ("no-store" :: MisoString)]
  response <- Web.await =<< Web.call (jsg "window") "fetch" ("maps/" <> file, options)
  ok <- Web.get response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< Web.call headers "has" ["X-Mparkour-Dev" :: MisoString]
  text' <- fromJSValUnchecked =<< Web.await =<< Web.call response "text" ()
  pure (if ok then Just (text', dev) else Nothing)

-- | In development, polls the maps and sends the text of each that changes. Takes the text
-- that they have now.
watchMaps :: Map MisoString MisoString -> Sub Screen Msg
watchMaps initial sink _ = go initial
  where
    go texts = threadDelay 250000 >> Map.traverseWithKey check texts >>= go
    check file old =
      fetchMap file >>= \case
        Just (new, _) | new /= old -> new <$ sink (Change (changeMap file new))
        _same -> pure old

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
