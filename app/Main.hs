{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim.
--
-- The course is a TrenchBroom map: @maps/ground-run.map@, or @maps/NAME.map@
-- for @?map=NAME@. Under @nix run .#dev@ the map is reloaded when it changes.
--
-- Each frame moves the "Model" on to the frame's time and draws the state
-- interpolated between the last two ticks.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (forM_, unless, when)
import Data.Char (isAlphaNum, toLower)
import Data.IORef
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Input (Input)
import Input qualified
import Miso (DOMRef, Effect, Phase (BUBBLE), Sub, View, component, defaultEvents, put, rAFSub, startApp, sync)
import Miso qualified
import Miso.Canvas qualified as Canvas
import Miso.DSL (fromJSValUnchecked, jsg, setField, (!))
import Miso.Html.Element (div_)
import Miso.Html.Property (class_, id_)
import Miso.String (MisoString, fromMisoString, ms)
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
    startSound = Sound.resume game.audio >> readIORef game.model >>= applyVolumes game . (.options)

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
  rainfall <- Sound.intensity game.audio
  start <- Web.performanceNow
  readIORef game.scene >>= mapM_ (`Render.draw` frame rainfall m)
  end <- Web.performanceNow
  modifyIORef' game.model (\now -> now{drawMs = end - start})
  showLive m

-- | Changes the model, and brings what the browser remembers and does up to date with it.
change :: Game -> (Model -> (Model, a)) -> IO (Model, a)
change game f = do
  before <- readIORef game.model
  let (m, result) = f before
  writeIORef game.model $! m
  unless (m.options `same` before.options) $ applyOptions game.input m.options >> applyVolumes game m.options >> Storage.saveOptions m.options
  when (m.best /= before.best) $ forM_ m.best (Storage.saveBest m.mapName)
  when (m.bestScore /= before.bestScore) $ Storage.saveBest infiniteName m.bestScore
  when (m.page /= before.page) $ case m.page of
    Rebinding _ -> Input.captureKeys game.input
    _other -> pure ()
  pure (m, result)

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.configure input (o.sensitivity / 1000) o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> Web.call_ style "setProperty" (ms ("--" <> map toLower (show role)), ms (toHex colour))

applyVolumes :: Game -> Options -> IO ()
applyVolumes game o = Sound.setVolumes game.audio o.music o.effects

viewScreen :: Game -> Screen -> View () () Screen Msg
viewScreen game screen = div_ [class_ "game"] (Canvas.canvas_ [id_ "view", Miso.key_ (ms (show scheme))] initScene pure : viewHud screen)
  where
    initScene :: DOMRef -> IO ()
    initScene dom = do
      mapM_ Render.close =<< readIORef game.scene
      writeIORef game.scene . Just =<< Render.setup (colourOf scheme) dom
    -- As the canvas's key, so that another scheme gets a new canvas with a new scene.
    scheme = schemeOf screen.game.options

-- | What to draw, with how hard it rains (0 to 1) if it does.
frame :: Double -> Model -> Render.Frame
frame rainfall m =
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
    , rain = if m.options.rain then Just rainfall else Nothing
    }
  where
    lerpV a b t = a + t *^ (b - a)

main :: IO ()
main = do
  url <- mapUrl
  loaded <- fetchMap url
  case loaded of
    Nothing -> failure ("Couldn't load " <> url <> ".")
    Just (src, dev) -> case parseMap (fromMisoString src) of
      Left err -> failure (url <> ": " <> ms err)
      Right level -> do
        Render.installShaders
        input <- Input.install
        audio <- Sound.new
        phone <- flip Web.get "matches" =<< Web.call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
        options <- Storage.loadOptions (Storage.defaultOptions phone)
        applyOptions input options
        bestTime <- Storage.loadBest (mapNameOf url)
        bestScore <- fromMaybe 0 <$> Storage.loadBest infiniteName
        seed <- mkStdGen . fromInteger . round <$> (fromJSValUnchecked =<< Web.call (jsg "Date") "now" () :: IO Double)
        let start = initialModel level (mapNameOf url) phone options seed bestTime bestScore
        model <- newIORef start
        scene <- newIORef Nothing
        let game = Game{model, input, audio, scene}
        startApp
          (Map.insert "input" BUBBLE defaultEvents)
          (component (screenOf start) (update game) (viewScreen game)){Miso.subs = gameLoop game : [watchMap url src | dev]}
  where
    failure msg = do
      body <- jsg "document" ! ("body" :: MisoString)
      setField body "textContent" msg

-- | What infinite mode's best score is saved under. Maps' names end in @.map@.
infiniteName :: MisoString
infiniteName = "infinite"

mapNameOf :: MisoString -> MisoString
mapNameOf = ms . reverse . takeWhile (/= '/') . reverse . fromMisoString

mapUrl :: IO MisoString
mapUrl = do
  search <- Web.get (jsg "location") "search" :: IO MisoString
  params <- Web.new "URLSearchParams" [search]
  name <- fromJSValUnchecked =<< Web.call params "get" ["map" :: MisoString]
  pure ("maps/" <> maybe "ground-run" (ms . filter safe . fromMisoString) name <> ".map")
  where
    safe c = isAlphaNum c || c `elem` ("-_" :: String)

-- | A file's text, and whether the server marked it as served for development.
fetchMap :: MisoString -> IO (Maybe (MisoString, Bool))
fetchMap url = (`Web.orElse` pure Nothing) $ do
  options <- Web.object ["cache" Web.:= ("no-store" :: MisoString)]
  response <- Web.await =<< Web.call (jsg "window") "fetch" (url, options)
  ok <- Web.get response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< Web.call headers "has" ["X-Mparkour-Dev" :: MisoString]
  text' <- fromJSValUnchecked =<< Web.await =<< Web.call response "text" ()
  pure (if ok then Just (text', dev) else Nothing)

-- | In development, polls the map and sends its text when it changes.
watchMap :: MisoString -> MisoString -> Sub Screen Msg
watchMap url initial sink _ = go initial
  where
    go lastText = do
      threadDelay 250000
      new <- maybe lastText fst <$> fetchMap url
      when (new /= lastText) $ sink (Change (changeMap new))
      go new

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
