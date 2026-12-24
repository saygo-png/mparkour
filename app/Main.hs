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
import Control.Monad (forM_, unless, void, when)
import Data.Char (toLower)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Input (Input)
import Input qualified
import Miso (Component, Effect, Phase (BUBBLE), Sub, Topic, View, component, defaultEvents, getContext, modifyContext, publish, put, startAppWithContext, subscribe, sync, sync_, topic, (+>))
import Miso qualified
import Miso.DSL (Function (..), asyncCallback1, fromJSValUnchecked, jsg, requestAnimationFrame, setField, (!))
import Miso.FFI (addEventListener)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Model
import Mparkour.Config (tickDt)
import Mparkour.Level (Checkpoint (..), Level (..))
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Scheme (colourOf, toHex)
import Mparkour.Sim
import Render qualified
import Sound qualified
import Storage (Options (..), same, schemeOf)
import Storage qualified
import System.IO (fixIO)
import System.Random (mkStdGen)
import View
import Web qualified

-- | What the parts of the page share: miso's context. No part uses it in its view, so
-- changing it draws nothing: a part shows the game as it was when it was told to 'Refresh'.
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
update :: Devices -> MisoString -> (Model -> a) -> Msg -> Effect World () a Msg
update devices name pick = \case
  Mounted -> subscribe (if name `elem` ["page", "hud"] then inGame else inMenu) (\() -> Refresh) (const Refresh)
  Refresh -> getContext >>= put . pick . (.now)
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
      sync_ (remember devices w.told w.now >> publish inGame () >> unless w.now.playing (publish inMenu ()))
      modifyContext (\w' -> w'{told = w.now})

-- | A change of the game, with the input until now.
changed :: Devices -> (Model -> Model) -> IO Msg
changed devices f = do
  t <- Web.performanceNow
  raws <- Input.drain devices.input t
  pure (Changed t raws f)

-- | Tell the parts of the page to refresh: those that show while playing, and the menu's. The
-- game waits for each part that miso draws, so the menu's parts wait until the game is paused.
inGame, inMenu :: Topic ()
inGame = topic "game"
inMenu = topic "menu"

-- | The browser's frames, and when it locks or frees the pointer. Miso's 'Miso.rAFSub' has a
-- synchronous callback, which leaves miso's thread asleep unless it is drawing the page.
browserSub :: Input -> Sub a Msg
browserSub input sink _ = do
  -- After the listener in "Input".
  document <- jsg "document"
  Function onLock <- addEventListener document "pointerlockchange" (\_ -> sink (Change id))
  onFrame <- fixIO $ \onFrame -> asyncCallback1 $ \time -> do
    _ <- requestAnimationFrame onFrame
    t <- fromJSValUnchecked time
    sink =<< Frame t <$> Input.drain input t <*> Input.currentLook input
  mapM_ Web.keepForever [onLock, onFrame]
  void (requestAnimationFrame onFrame)

-- | Shows and plays the game as it is now. How long the drawing took, in ms.
draw :: Devices -> World -> IO Double
draw devices w = do
  mapM_ (Sound.play devices.audio) w.sounds
  Sound.setGa devices.audio (if m.playing then chargeOf . (.gaTime) <$> m.cur.ga else Nothing)
  Sound.setGlide devices.audio (m.playing && gliding m.cur)
  start <- Web.performanceNow
  mapM_ (`Render.draw` frame m) w.scene
  end <- Web.performanceNow
  showLive m
  pure (end - start)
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

-- | A part of the page: its name, what it shows of the game, and how.
part :: Devices -> Model -> MisoString -> (Model -> a) -> (a -> View World () a Msg) -> Component World () a Msg
part devices start name pick view = (component (pick start) (update devices name pick) view){Miso.mount = Just Mounted}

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
      let devices = Devices{input, audio}
          page = part devices start "page" shownPage (viewPage (\name pick view -> name +> part devices start name pick view))
      startAppWithContext
        (Map.insert "input" BUBBLE defaultEvents)
        World{now = start, told = start, sounds = [], scene = Nothing}
        page{Miso.subs = browserSub input : [watchMaps (Map.fromList [(l.gameMap.file, l.source) | l <- maps]) | any (.dev) maps]}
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
watchMaps :: Map MisoString MisoString -> Sub a Msg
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
