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
import Control.Monad (forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Input (Input)
import Input qualified
import Miso (DOMRef, Effect, Phase (BUBBLE), Sub, View, component, defaultEvents, put, rAFSub, startApp, sync)
import Miso qualified
import Miso.Canvas qualified as Canvas
import Miso.DSL (fromJSValUnchecked, jsg, setField, (!))
import Miso.Html.Element (div_)
import Miso.Html.Property (class_, id_)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Model
import Mparkour.Config (tickDt)
import Mparkour.Level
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

-- | Everything the game loop works on.
data Game = Game
  { model :: IORef Model
  , input :: Input
  , audio :: Sound.Audio
  , scene :: IORef (Maybe Render.Scene3D)
  -- ^ Once the canvas is there.
  }

-- | The game's own model changes in every frame, so it is kept here, not in miso.
update :: Game -> Msg -> Effect () () Screen Msg
update game = \case
  Show m -> put (screenOf m)
  Play f -> sync (Show . fst <$> (startSound >> Input.requestLock game.input >> change game (\m -> (f m, ()))))
  Change f -> sync (Show . fst <$> change game (\m -> (f m, ())))
  where
    startSound = Sound.resume game.audio >> readIORef game.model >>= Sound.setVolume game.audio . (.options.volume)

-- | Runs and draws the game in every frame, right in the browser's callback. As a
-- message to 'update' it would come late: miso handles those one after another, and
-- waits for the next frame whenever it draws the page.
gameLoop :: Game -> Sub Screen Msg
gameLoop game sink misoModel = do
  shown <- newIORef . screenOf =<< readIORef game.model
  let everyFrame t = do
        nextFrame game t `catch` \(e :: SomeException) -> Miso.consoleError (ms (show e))
        before <- readIORef shown
        now <- screenOf <$> readIORef game.model
        when (now /= before) $ sink (Show now.game)
        writeIORef shown now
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
  when (isNothing before.cur.finishedAt && isJust m.cur.finishedAt) $ forM_ (Map.lookup m.mapName m.maps) $ \g -> Storage.saveRuns g.file g.runs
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

viewScreen :: Game -> Screen -> View () () Screen Msg
viewScreen game screen = div_ [class_ "game"] (Canvas.canvas_ [id_ "view", Miso.key_ (ms (show scheme))] initScene pure : viewHud screen)
  where
    initScene :: DOMRef -> IO ()
    initScene dom = do
      mapM_ Render.close =<< readIORef game.scene
      writeIORef game.scene . Just =<< Render.setup (colourOf scheme) dom
    -- As the canvas's key, so that another scheme gets a new canvas with a new scene.
    scheme = schemeOf screen.game.options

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
  Render.installShaders
  params <- Web.new "URLSearchParams" [jsg "location" ! ("search" :: MisoString)]
  asked <- fromJSValUnchecked =<< Web.call params "get" ["preview" :: MisoString]
  maybe play preview asked

-- | Only a picture of one of the maps, for the map selection: web/previews.mjs saves it.
preview :: MisoString -> IO ()
preview file = do
  source <- maybe "" fst <$> fetchMap file
  forM_ (parseMap (fromMisoString source)) $ \mapLevel -> do
    let m = initialModel (GameMap{file, mapLevel, picture = "", runs = []} :| []) False (Storage.defaultOptions False) (mkStdGen 0) 0
        (eye, view) = overview mapLevel
    canvas <- Web.call (jsg "document") "createElement" ["canvas" :: MisoString]
    scene <- Render.setup (colourOf (schemeOf m.options)) canvas
    -- By then, everything has dissolved into the level.
    threadDelay 2000000
    url <- Render.picture scene (frame m){Render.eye, Render.view, Render.rain = False}
    image <- Web.new "Image" ()
    setField image "src" url
    Web.call_ (jsg "document" ! ("body" :: MisoString)) "append" [image]

-- | Where to look at a level from, and which way: past the start to the next checkpoint, from
-- behind and above, from the side where nothing is in the way. If there is none, from the start itself.
overview :: Level -> (Vec, Quaternion)
overview level = (from, look (atan2 (-d.x) (-d.z)) (asin d.y))
  where
    d = normalize (to - from)
    (from, to) = fromMaybe (start + 1.6 *^ up, start + 20 *^ along + up) (find clear [beside (-1), beside 1])
    (start, next) = case map (.cpCentre) level.checkpoints of
      a : b : _ -> (a, b)
      centres -> (sum centres, sum centres)
    along = normOr (V3 0 0 (-1)) (horizontal (next - start))
    beside side = (start - 14 *^ along + (13 * side) *^ cross along up + 11 *^ up, start + 20 *^ along + 2 *^ up)
    clear (eye, _) = lineOfSight level eye (start + up)

play :: IO ()
play = do
  files <- Web.filesIn "maps"
  loaded <- sequence <$> mapM loadMap (filter (".map" `Miso.String.isSuffixOf`) files)
  case loaded of
    Left err -> failure err
    Right maps | Just gameMaps <- nonEmpty (map (.gameMap) maps) -> do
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
      let game = Game{model, input, audio, scene}
      startApp
        (Map.insert "input" BUBBLE defaultEvents)
        (component (screenOf start) (update game) (viewScreen game))
          { Miso.subs = gameLoop game : [watchMap game (Map.fromList [(l.gameMap.file, l.source) | l <- maps]) | any (.dev) maps]
          }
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
