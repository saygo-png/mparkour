{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim.
--
-- The courses are the TrenchBroom maps in @maps/@. Under @nix run .#dev@ the one being
-- played is reloaded when it changes.
--
-- Each frame moves the "Model" on to the frame's time and draws the state
-- interpolated between the last two ticks.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (forM_, unless, void, when)
import Data.Char (toLower)
import Data.IORef
import Data.List.NonEmpty (nonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Input (Input)
import Input qualified
import Miso (Component, DOMRef, Effect, Phase (BUBBLE), Sink, Sub, component, defaultEvents, put, rAFSub, startApp, sync_, (+>))
import Miso qualified
import Miso.Canvas qualified as Canvas
import Miso.DSL (asyncCallback, fromJSValUnchecked, jsg, setField, (!))
import Miso.Html.Element (div_)
import Miso.Html.Property (id_)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Model
import Mparkour.Config (tickDt)
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Scheme (Scheme, colourOf, toHex)
import Mparkour.Sim
import Render qualified
import Sound qualified
import Storage (Options (..), same, schemeOf)
import Storage qualified
import System.Random (mkStdGen)
import View
import Web qualified

-- | Everything the game loop works on.
data Game = Game
  { model :: IORef Model
  , input :: Input
  , audio :: Sound.Audio
  , scene :: IORef (Maybe Render.Scene3D)
  -- ^ Once the canvas is there.
  , shown :: IORef (Map Part (Sink Msg, Screen))
  -- ^ How to show each part of the page, and what it shows now.
  , planned :: IORef [IO ()]
  -- ^ What the next frames do instead of moving and drawing the game.
  }

-- | The game's own model changes in every frame, so it is kept here, not in miso.
update :: Game -> Msg -> Effect () () Screen Msg
update game = \case
  Show screen -> put screen
  Play f -> sync_ (startSound >> Input.requestLock game.input >> respond game (\m -> m{page = Starting}) >> modifyIORef' game.planned (<> [void (change game ((,()) . f))]))
  Change f -> sync_ (respond game f)
  where
    startSound = Sound.resume game.audio >> readIORef game.model >>= Sound.setVolume game.audio . (.options.volume)

-- | Changes the game and shows it on the page in the next frame. That frame is only for the
-- page: a new course or colorscheme takes long to make and draw.
respond :: Game -> (Model -> Model) -> IO ()
respond game f = do
  t <- Web.performanceNow
  raws <- Input.drain game.input t
  _ <- change game (\m -> (takeInput t raws (f m), ()))
  modifyIORef' game.planned (\planned -> if null planned then [pure ()] else planned)
  showParts game =<< changedParts game (< Backdrop)

-- | Which of these parts of the page don't show the game as it is now.
changedParts :: Game -> (Part -> Bool) -> IO [Part]
changedParts game which = do
  m <- readIORef game.model
  Map.keys . Map.filterWithKey (\part (_, screen) -> which part && screen /= screenOf part m) <$> readIORef game.shown

showParts :: Game -> [Part] -> IO ()
showParts game parts = do
  m <- readIORef game.model
  shown <- readIORef game.shown
  forM_ parts $ \part -> forM_ (Map.lookup part shown) $ \(sink, _) -> do
    let screen = screenOf part m
    modifyIORef' game.shown (Map.insert part (sink, screen))
    sink (Show screen)

-- | Runs and draws the game in every frame, right in the browser's callback. As a
-- message to 'update' it would come late: miso handles those one after another, and
-- waits for the next frame whenever it draws the page.
gameLoop :: Game -> Sub Screen Msg
gameLoop game _ misoModel = do
  -- Miso's thread only wakes up at once in an async callback. Told by the browser's
  -- frame callback itself, it would sleep until the next garbage collection, for dozens of frames.
  showNow <- asyncCallback $ showParts game =<< changedParts game (const True)
  -- After the listener in "Input".
  onLock <- asyncCallback $ respond game id >> (showParts game =<< changedParts game (const True))
  Web.keepForever onLock
  Web.call_ (jsg "document") "addEventListener" ("pointerlockchange" :: MisoString, onLock)
  let everyFrame t = do
        planned <- readIORef game.planned
        modifyIORef' game.planned (drop 1)
        fromMaybe (nextFrame game t) (listToMaybe planned) `catch` \(e :: SomeException) -> Miso.consoleError (ms (show e))
        changed <- if null planned then changedParts game (const True) else pure []
        unless (null changed) $ Web.call_ (jsg "window") "queueMicrotask" [showNow]
  rAFSub id everyFrame misoModel

nextFrame :: Game -> Double -> IO ()
nextFrame game t = do
  raws <- Input.drain game.input t
  camera <- Input.currentLook game.input
  (m, sounds) <- change game (stepFrame t raws camera)
  mapM_ (Sound.play game.audio) sounds
  Sound.setGa game.audio (if m.playing then chargeOf . (.gaTime) <$> m.cur.ga else Nothing)
  Sound.setGlide game.audio (m.playing && gliding m.cur)
  start <- Web.performanceNow
  readIORef game.scene >>= mapM_ (`Render.draw` frame m)
  end <- Web.performanceNow
  modifyIORef' game.model (\now -> now{drawMs = end - start})
  showLive m

-- | Changes the model, and brings what the browser remembers and does up to date with it.
change :: Game -> (Model -> (Model, a)) -> IO (Model, a)
change game f = do
  before <- readIORef game.model
  let (m, result) = f before
  writeIORef game.model $! m
  unless (m.options `same` before.options) $ applyOptions game.input m.options >> Sound.setVolume game.audio m.options.volume >> Storage.saveOptions m.options
  unless (m.maps `same` before.maps) $ forM_ (Map.lookup m.mapName m.maps) $ \g -> Storage.saveRuns g.file g.runs
  when (m.bestScore /= before.bestScore) $ Storage.saveBest m.bestScore
  when (m.page /= before.page) $ case m.page of
    Rebinding _ -> Input.captureKeys game.input
    _other -> pure ()
  pure (m, result)

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.configure input (o.sensitivity / 1000) o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> Web.call_ style "setProperty" (ms ("--" <> map toLower (show role)), ms (toHex colour))

-- | A part of the page, with its parts.
pagePart :: Game -> Model -> Part -> Component () () Screen Msg
pagePart game start part = (component screen (update game) view){Miso.subs = [\sink _ -> modifyIORef' game.shown (Map.insert part (sink, screen))]}
  where
    screen = screenOf part start
    view now
      | part == Backdrop = div_ [] [canvas (schemeOf now.game.options)]
      | otherwise = viewPart (\inner -> ms (show inner) +> pagePart game start inner) now
    -- With a key, so that another scheme gets a new canvas with a new scene.
    canvas scheme = Canvas.canvas_ [id_ "view", Miso.key_ (ms (show scheme))] (initScene scheme) pure
    initScene :: Scheme -> DOMRef -> IO ()
    initScene scheme dom = do
      mapM_ Render.close =<< readIORef game.scene
      writeIORef game.scene . Just =<< Render.setup (colourOf scheme) dom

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
      model <- newIORef start
      scene <- newIORef Nothing
      shown <- newIORef Map.empty
      planned <- newIORef []
      let game = Game{model, input, audio, scene, shown, planned}
          page = pagePart game start WholePage
      startApp
        (Map.insert "input" BUBBLE defaultEvents)
        page{Miso.subs = page.subs ++ gameLoop game : [watchMap game (Map.fromList [(l.gameMap.file, l.source) | l <- maps]) | any (.dev) maps]}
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

-- | In development, polls the map being played and sends its text when it changes. Takes
-- the text that each map has now.
watchMap :: Game -> Map MisoString MisoString -> Sub Screen Msg
watchMap game initial sink _ = go initial
  where
    go texts = do
      threadDelay 250000
      file <- (.mapName) <$> readIORef game.model
      fetchMap file >>= \case
        Just (new, _) | Map.lookup file texts /= Just new -> do
          sink (Change (changeMap file new))
          go (Map.insert file new texts)
        _same -> go texts

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
