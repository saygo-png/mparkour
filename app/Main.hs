{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The browser game: a miso app around the pure sim. Each frame is a message to 'update', which
-- moves the "Model" on to the frame's time and draws it.
module Main (main) where

import Control.Concurrent (MVar, ThreadId, forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, tryTakeMVar)
import Control.Exception (evaluate)
import Control.Monad (forM_, mfilter, unless, void, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (find)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Input (Input)
import Input qualified
import Miso (Component, Effect, Phase (BUBBLE), Sub, Topic, View, component, defaultEvents, getContext, modifyContext, publish, put, startAppWithContext, subscribe, sync, sync_, topic, (+>))
import Miso qualified
import Miso.DSL (Function (..), asyncCallback1, fromJSValUnchecked, jsg, requestAnimationFrame, setField, (!))
import Miso.FFI (addEventListener)
import Miso.FFI qualified
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified
import Model
import Mparkour.Config (tickDt)
import Mparkour.Ghosts (Log (..), Origin (..), Start (..))
import Mparkour.Ghosts qualified as Ghosts (Ghost (..))
import Mparkour.Level (Checkpoint (..), Level (..), emptyLevel)
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Procedural (Making)
import Mparkour.Scheme (colourOf, toHex)
import Mparkour.Sim
import Net qualified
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
  -- ^ The game that the page and the browser were last told about.
  , scene :: Maybe Render.Scene3D
  -- ^ Once the canvas is there.
  }

instance Eq World where
  _ == _ = True

data Devices = Devices
  { input :: Input
  , audio :: Sound.Audio
  , sent :: Net.Sent
  , moved :: MVar ()
  -- ^ Full once the game has moved on to the last frame, so that the next one may come.
  , maker :: MVar ThreadId
  -- ^ What makes the latest procedural map.
  , progress :: IORef [Making]
  -- ^ How far that map is, and after each step of work.
  }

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
    modifyContext (\w -> w{now = nextFrame t raws camera w.now})
    sync (pure (Draw t))
  Draw t -> do
    w <- getContext
    sync $ case w.now.making of
      Just _ -> Worked <$> readIORef devices.progress <* putMVar devices.moved ()
      Nothing -> do
        putMVar devices.moved ()
        -- Not for a frame that only did what was planned, nor for one that already has a later one.
        if w.now.lastFrame == Just t then Drawn t <$> draw devices w else pure Tell
  Worked progress -> do
    modifyContext (\w -> w{now = worked progress w.now})
    -- The loading screen stays until the map is drawn.
    unless (null (drop 1 progress)) $ sync (pure Tell)
  Drawn t drawMs -> do
    w <- getContext
    modifyContext (\w' -> w'{now = w'.now{drawMs, sounds = []}})
    when (w.now.lastFrame == Just t) (refresh w)
  Tell -> getContext >>= refresh
  NewCanvas scheme dom -> do
    w <- getContext
    let noWebGL = Change (\m -> m{problem = Just "The game can't be drawn: the browser has no WebGL 2."})
    sync (mapM_ Render.close w.scene >> maybe noWebGL NewScene <$> Render.setup (colourOf scheme) dom)
  NewScene scene -> modifyContext (\w -> w{scene = Just scene})
  Play f -> do
    w <- getContext
    sync_ (Sound.resume devices.audio >> Sound.setVolume devices.audio w.now.options.volume >> Input.requestLock devices.input)
    sync (changed devices (\m -> m{page = Starting, planned = [id, f]}))
  Make f -> do
    w <- getContext
    sync_ (Sound.resume devices.audio >> mapM_ (makeMap devices) (f w.now).making)
    sync (changed devices f)
  Change f -> sync (changed devices f)
  Heard f -> modifyContext (\w -> w{now = f w.now})
  -- Another address loads the page again.
  EnterRoom new -> sync_ $ do
    secret <- if new then ("room=" <>) <$> (fromJSValUnchecked =<< Web.call (jsg "crypto") "randomUUID" ()) else pure ""
    setField (jsg "location") "hash" (secret :: MisoString)
  CopyLink link -> sync $ do
    clipboard <- jsg "navigator" ! ("clipboard" :: MisoString)
    -- 'Web.await' is lazy.
    (Heard (inRoom (\r -> r{copied = True})) <$ (evaluate =<< Web.await =<< Web.call clipboard "writeText" [link])) `Web.orElse` pure Tell
  Changed t raws f -> modifyContext (\w -> w{now = respond t raws f w.now}) >> sync (pure Tell)
  where
    refresh w = do
      sync_ (remember devices w.told w.now >> publish inGame () >> unless w.now.playing (publish inMenu ()))
      let counts = all (isNothing . (.cur.skippedFrom)) [w.told, w.now]
      when (counts && isNothing w.told.cur.finishedAt && isJust w.now.cur.finishedAt) $ sync (changed devices . addRun =<< Web.dateNow)
      modifyContext (\w' -> w'{told = w.now})

-- | A change of the game, with the input until now.
changed :: Devices -> (Model -> Model) -> IO Msg
changed devices f = do
  t <- Miso.FFI.now
  raws <- Input.drain devices.input t
  pure (Changed t raws f)

-- | Tell the parts of the page to refresh: those that show while playing, and the menu's. The
-- game waits for each part that miso draws, so the menu's parts wait until the game is paused.
inGame, inMenu :: Topic ()
inGame = topic "game"
inMenu = topic "menu"

-- | The browser's frames, and when it locks or frees the pointer. Miso's 'Miso.rAFSub' has a
-- synchronous callback, which leaves miso's thread asleep unless it is drawing the page.
browserSub :: Devices -> Sub a Msg
browserSub Devices{input, moved} sink _ = do
  -- After the listener in "Input".
  document <- jsg "document"
  Function onLock <- addEventListener document "pointerlockchange" (\_ -> sink (Change id))
  onFrame <- fixIO $ \onFrame -> asyncCallback1 $ \time -> do
    t <- fromJSValUnchecked time
    sink =<< Frame t <$> Input.drain input t <*> Input.currentLook input
    -- Frames that come faster than the game can keep up with would pile up.
    takeMVar moved
    void (requestAnimationFrame onFrame)
  mapM_ Web.keepForever [onLock, onFrame]
  void (requestAnimationFrame onFrame)

-- | Makes a map in a thread of its own, because hidden pages have no frames. There, timers are slow too.
makeMap :: Devices -> [Making] -> IO ()
makeMap devices steps = stopMaking devices >> writeIORef devices.progress steps >> forkIO (go steps) >>= putMVar devices.maker
  where
    go now = do
      later <- workOn now
      writeIORef devices.progress later
      hidden <- Web.get (jsg "document") "hidden"
      unless hidden $ threadDelay 4000
      unless (null (drop 1 later)) $ go later

stopMaking :: Devices -> IO ()
stopMaking devices = mapM_ killThread =<< tryTakeMVar devices.maker

-- | Works on a map for a while, but not for so long that the page stops responding.
workOn :: [a] -> IO [a]
workOn steps = do
  start <- Miso.FFI.now
  let go n = \case
        _ : later@(_ : _) -> do
          t <- Miso.FFI.now
          if t - start < 20 && n < most then go (n + 1) later else pure later
        done -> pure done
  go 1 steps
  where
    -- For a clock that stands still, as in the browser test.
    most = 200 :: Int

-- | Shows and plays the game as it is now. How long the drawing took, in ms.
draw :: Devices -> World -> IO Double
draw devices w = do
  mapM_ (Sound.play devices.audio) m.sounds
  Sound.setGa devices.audio (if m.playing then chargeOf . (.gaTime) <$> m.cur.ga else Nothing)
  Sound.setGlide devices.audio (m.playing && gliding m.cur)
  start <- Miso.FFI.now
  mapM_ (`Render.draw` frame m) w.scene
  end <- Miso.FFI.now
  showLive m
  Net.tell devices.sent m
  pure (end - start)
  where
    m = w.now

remember :: Devices -> Model -> Model -> IO ()
remember devices before m = do
  unless (m.options `same` before.options) $ applyOptions devices.input m.options >> Sound.setVolume devices.audio m.options.volume >> Storage.saveOptions m.options
  unless (m.maps `same` before.maps) $ forM_ (Map.lookup m.mapName m.maps) $ \g -> Storage.save ("runs." <> g.file) g.runs
  when (m.bestScore /= before.bestScore) $ Storage.save "best.infinite" m.bestScore
  when (isJust before.making && isNothing m.making) $ stopMaking devices
  when (m.page /= before.page) $ sequence_ [Input.captureKeys devices.input | Rebinding _ <- [m.page]]

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.configure input (o.sensitivity / 1000) o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> Web.call_ style "setProperty" (ms ("--" <> map toLower (show role)), ms (toHex colour))

part :: Devices -> Model -> MisoString -> (Model -> a) -> (a -> View World () a Msg) -> Component World () a Msg
part devices start name pick view = (component (pick start) (update devices name pick) view){Miso.mount = Just Mounted}

frame :: Model -> Render.Frame
frame m =
  Render.Frame
    { level = m.course.level
    , levelNumber = m.course.number
    , picked = picked m
    , -- Respawns jump; the rest is interpolated.
      eye = partWay (eyePos m.prev) (eyePos m.cur) m.alpha
    , view = if m.playing then uncurry look m.camera else look m.cur.yaw m.cur.pitch
    , crystals = activeCrystals (levelOf m) m.cur
    , target = aimOf m.cur
    , beamed = fst <$> m.cur.beam
    , checkpoint = m.cur.checkpoint
    , collected = m.cur.collected
    , sinceGa = (.gaTime) <$> m.cur.ga
    , bhop = (\(ground, at) -> (ground, (fromIntegral (m.simTick - at) - 1 + m.alpha) * tickDt)) <$> m.bhop
    , bhopStored = m.cur.bhopStored
    , skipped = isJust m.cur.skippedFrom
    , others =
        [ Render.Ghost{name = ms g.name, feet = between (.pos), sees}
        | Just r <- [m.room]
        , g <- Map.elems r.others
        , isHere m g
        , let between at = partWay (at g.before) (at g.now) (g.time - fromIntegral g.played + 1)
              sees =
                (frame m{room = Nothing})
                  { Render.eye = between eyePos
                  , Render.view = look g.now.yaw g.now.pitch
                  , Render.target = aimOf g.now
                  , Render.beamed = fst <$> g.now.beam
                  , Render.sinceGa = (.gaTime) <$> g.now.ga
                  , Render.bhop = (\(ground, at) -> (ground, (g.time - fromIntegral at) * tickDt)) <$> g.bhop
                  , Render.bhopStored = g.now.bhopStored
                  , Render.skipped = isJust g.now.skippedFrom
                  }
        ]
    , way = snd <$> (pickedWay =<< m.guide)
    , fov = m.options.fov
    , noise = m.options.noise
    , rain = m.options.rain
    }
  where
    aimOf p = maybe (gaTarget (levelOf m) p) (Just . (.gaGoal)) p.ga
    partWay a b t = if norm (b - a) > 3 then b else a + t *^ (b - a)

main :: IO ()
main = do
  Render.installShaders
  params <- Web.new "URLSearchParams" [jsg "location" ! ("search" :: MisoString)]
  let param name = fromJSValUnchecked =<< Web.call params "get" [name :: MisoString]
  maybe (play =<< param "play") preview =<< param "preview"

-- | Only a picture of one of the maps, for the map selection: web/previews.mjs saves it.
preview :: MisoString -> IO ()
preview file = do
  source <- maybe "" fst <$> fetchMap file
  forM_ (parseMap (fromMisoString source)) $ \mapLevel -> do
    let m = playMap file (addMap GameMap{file, mapLevel, picture = "", runs = []} (initialModel False (Storage.defaultOptions False) (mkStdGen 0) 0))
        (eye, view) = overview mapLevel
    canvas <- Web.newCanvas
    made <- Render.setup (colourOf (schemeOf m.options)) canvas
    forM_ made $ \scene -> do
      -- By then, everything has dissolved into the level.
      threadDelay 2000000
      url <- Render.picture scene (frame m){Render.eye, Render.view, Render.fov = 73, Render.rain = False}
      image <- Web.new "Image" ()
      setField image "src" url
      Web.call_ Web.body "append" [image]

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

-- | The game. It opens on the menu, or on the map that the link names.
play :: Maybe MisoString -> IO ()
play linked = do
  input <- Input.install
  audio <- Sound.new
  phone <- flip Web.get "matches" =<< Web.call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
  options <- Storage.loadOptions (Storage.defaultOptions phone)
  applyOptions input options
  bestScore <- fromMaybe 0 <$> Storage.load "best.infinite"
  moved <- newEmptyMVar
  maker <- newEmptyMVar
  progress <- newIORef []
  sent <- newIORef Net.notYet
  link <- Web.get (jsg "location") "href"
  seed <- mkStdGen . fromInteger . round <$> (fromJSValUnchecked =<< Web.call (jsg "Date") "now" () :: IO Double)
  canSave <- Storage.works
  let start = (initialModel phone options seed bestScore){canSave, page = if isJust linked then Starting else maybe (Maps Nothing) (const Multiplayer) secret, room}
      -- 122 random bits. What is shorter could be guessed.
      secret = mfilter ((== 36) . Miso.String.length) (Just (Miso.String.drop 6 (snd (Miso.String.breakOn "#room=" link))))
      room = Room{link, copied = False, mine = Log (Start 0 (FromFile "") 0 0 mempty) mempty, others = Map.empty} <$ secret
      devices = Devices{input, audio, sent, moved, maker, progress}
      page = part devices start "page" shownPage (viewPage (\name pick view -> name +> part devices start name pick view))
  startAppWithContext
    (Map.insert "input" BUBBLE defaultEvents)
    World{now = start, told = start, scene = Nothing}
    page{Miso.subs = [browserSub devices, loadMaps linked] <> [\sink _ -> Net.join sent (sink . Heard) s | Just s <- [secret]]}

-- | Sends the maps as they load. The menu is there before them, so that the page loads fast.
loadMaps :: Maybe MisoString -> Sub a Msg
loadMaps linked sink _ = do
  files <- filter (".map" `Miso.String.isSuffixOf`) <$> Web.filesIn "maps"
  when (null files) $ sink (Change (\m -> m{problem = Just "The maps didn't load."}))
  let ready file = when (linked == Just file) $ sink (Change (invite file))
  forM_ linked $ \file -> unless (file `elem` files) (ready file)
  forM_ files $ \file -> Web.background $ do
    fetched <- fetchMap file
    -- Fetched, because the single HTML file of the game has its files behind @fetch@.
    -- A map without a picture can still be played.
    picture <- (`Web.orElse` pure "") $ do
      blob <- (`Web.contents` "blob") =<< Web.fetch ("maps/" <> Miso.String.dropEnd 4 file <> ".webp") []
      fromJSValUnchecked =<< Web.call (jsg "URL") "createObjectURL" [blob]
    runs <- Storage.load ("runs." <> file)
    -- Older versions of the game saved only the times, or only the best one.
    times <- Storage.load ("runs." <> file)
    best <- Storage.load ("best." <> file)
    let g = GameMap{file, mapLevel = emptyLevel, picture, runs = fromMaybe [Run{seconds, date = ""} | seconds <- fromMaybe (maybeToList best) times] runs}
    sink . Change $ case fmap (parseMap . fromMisoString . fst) fetched of
      Nothing -> mapProblem file "not found"
      Just (Left err) -> mapProblem file (ms err)
      Just (Right mapLevel) -> addMap g{mapLevel}
    ready file
    forM_ fetched $ \(source, dev) -> when dev (watchMap g source sink)

-- | A map's text, and whether the server marked it as served for development.
fetchMap :: MisoString -> IO (Maybe (MisoString, Bool))
fetchMap file = (`Web.orElse` pure Nothing) $ do
  response <- Web.fetch ("maps/" <> file) ["cache" Web.:= ("no-store" :: MisoString)]
  ok <- Web.get response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< Web.call headers "has" ["X-Mparkour-Dev" :: MisoString]
  source <- fromJSValUnchecked =<< Web.contents response "text"
  pure (if ok then Just (source, dev) else Nothing)

-- | In development, polls a map, whose text is this now, and sends its changes.
watchMap :: GameMap -> MisoString -> (Msg -> IO ()) -> IO ()
watchMap g old sink = do
  threadDelay 250000
  fetchMap g.file >>= \case
    Just (new, _) | new /= old -> sink (Change (changeMap g new)) >> watchMap g new sink
    _same -> watchMap g old sink

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
