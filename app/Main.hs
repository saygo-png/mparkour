{-# LANGUAGE CPP #-}

-- | The browser game: a miso app around the pure sim. Each frame is a message to 'update', which
-- moves the "Mparkour.Model" on to the frame's time and draws it.
module Main (main) where

import Control.Exception (AllocationLimitExceeded (..), finally, handle)
import Data.Map qualified as Map
import Data.Text qualified as T
import Input (Input)
import Input qualified
import Miso (Component, Effect, Sub, Topic, View, component, defaultEvents, getContext, modifyContext, publish, startAppWithContext, subscribe, sync, sync_, topic, (+>))
import Miso qualified
import Miso.DSL (asyncCallback1, requestAnimationFrame)
import Miso.FFI (addEventListener)
import Miso.FFI qualified
import Miso.String qualified
import Mparkour.FrameStats (FrameStats (drawMs))
import Mparkour.Ghosts (Origin (..), Run (..), bodyOf, logFromText)
import Mparkour.Ghosts qualified as Ghosts (Body (..), Ghost (..))
import Mparkour.Level hiding (OrbKind (..))
import Mparkour.MapFile (parseAbout, parseMap)
import Mparkour.Model hiding (jobs)
import Mparkour.Model qualified as Model
import Mparkour.Options
import Mparkour.Procedural (Making (..), buildMap)
import Mparkour.Scheme (colourOf, toHex)
import Mparkour.Sim
import Net qualified
import Render qualified
import Shading (installShaders)
import Sound qualified
import Storage (same)
import Storage qualified
import System.IO (fixIO)
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import System.Random (mkStdGen)
import View
import Web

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
  , jobs :: IORef (Double, [Job])
  -- ^ The maps to make now.
  , made :: IORef [Making]
  -- ^ How far they are.
  }

-- | Miso may take several messages at once, all with the context from before them. So the
-- game is only moved on inside of 'modifyContext', and shown by later messages.
--
-- Drawing the page keeps miso busy until the next frame, whose message then waits behind what is
-- left of this one. So the page is only drawn after the newest frame.
update :: Devices -> MisoString -> (Model -> a) -> Msg -> Effect World () a Msg
update devices name pick = \case
  Mounted -> subscribe (if name `elem` ["page", "hud"] then inGame else inMenu) (\() -> Refresh) (const Refresh)
  Refresh -> getContext >>= Miso.put . pick . (.now)
  Frame t raws camera made -> do
    modifyContext (\w -> w{now = nextFrame t raws camera made w.now})
    sync (pure (Draw t))
  Draw t -> do
    w <- getContext
    sync $ do
      putMVar devices.moved ()
      writeIORef devices.jobs $! Model.jobs w.now
      -- Not for a frame that only did what was planned, nor for one that already has a later one. The loading
      -- screen stays until the map is drawn.
      if w.now.lastFrame == Just t then Drawn t <$> draw devices w else pure Tell
  Drawn t drawMs -> do
    w <- getContext
    modifyContext (\w' -> w'{now = w'.now{frames = w'.now.frames{drawMs}, sounds = []}})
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
  Change f -> sync (changed devices f)
  Heard f -> modifyContext (\w -> w{now = f w.now})
  -- Another address loads the page again.
  EnterRoom new -> sync_ $ do
    secret <- if new then ("room=" <>) <$> (fromJSValUnchecked =<< call (jsg "crypto") "randomUUID" ()) else pure ""
    setField (jsg "location") "hash" (secret :: MisoString)
  CopyLink link -> sync $ do
    clipboard <- jsg "navigator" ! ("clipboard" :: MisoString)
    -- 'await' is lazy.
    (Heard (inRoom (\r -> r{copied = True})) <$ (evaluateWHNF =<< await =<< call clipboard "writeText" [link])) `orElse` pure Tell
  Changed t raws f -> modifyContext (\w -> w{now = respond t raws f w.now}) >> sync (pure Tell)
  where
    refresh w = do
      sync_ (remember devices w.told w.now >> publish inGame () >> unless w.now.playing (publish inMenu ()))
      let counts = all (isNothing . (.me.now.skippedFrom)) [w.told, w.now]
      when (counts && isNothing w.told.me.now.finishedAt && isJust w.now.me.now.finishedAt) $ sync (changed devices . addRun =<< dateNow)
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
browserSub Devices{input, moved, made} sink _ = do
  -- After the listener in "Input".
  document <- jsg "document"
  Function onLock <- addEventListener document "pointerlockchange" (\_ -> sink (Change id))
  onFrame <- fixIO $ \onFrame -> asyncCallback1 $ \time -> do
    t <- fromJSValUnchecked time
    sink =<< Frame t <$> Input.drain input t <*> Input.currentLook input <*> readIORef made
    -- Frames that come faster than the game can keep up with would pile up.
    takeMVar moved
    void (requestAnimationFrame onFrame)
  mapM_ keepForever [onLock, onFrame]
  void (requestAnimationFrame onFrame)

-- | Makes maps, in a thread of its own because hidden pages have no frames. There, timers are slow too.
makeMaps :: Devices -> IO ()
makeMaps devices = go []
  where
    -- With the steps of work left on the maps that there were jobs for.
    go before = do
      (time, wanted) <- readIORef devices.jobs
      let steps job = fromMaybe (buildMap job.plan) (find (any ((== job.plan) . (.plan)) . take 1) before)
          maps = map steps wanted
          made = concatMap (take 1) maps
      mapM_ evaluateWHNF_ made
      writeIORef devices.made made
      case break (\(job, now, _) -> not (job.done now)) (zip3 wanted made maps) of
        (_, []) -> threadDelay 50000 >> go maps
        (enough, (_, _, rest) : later) -> do
          next <- workOn time rest
          hidden <- prop (jsg "document") "hidden"
          unless hidden $ threadDelay 4000
          go (next : [others | (_, _, others) <- enough <> later])

-- | Works on a list for so many ms, and gives the rest of it, at least the last one. One step can take longer than a frame, so the work also
-- stops within one: it goes on from there the next time.
workOn :: Double -> [a] -> IO [a]
workOn time steps = do
  start <- Miso.FFI.now
  let go n rest = do
        t <- Miso.FFI.now
        if t - start >= time || n > most
          then pure rest
          else go (n + 1) =<< handle (\AllocationLimitExceeded -> pure rest) (portion rest `finally` disableAllocationLimit)
  go 1 steps
  where
    portion rest = do
      setAllocationCounter 300000
      enableAllocationLimit
      evaluateWHNF (case drop 1 rest of [] -> rest; later -> later)
    -- For a clock that stands still, as in the browser test.
    most = 200 :: Int

-- | Shows and plays the game as it is now. Gives how long the drawing took, in ms.
draw :: Devices -> World -> IO Double
draw devices w = do
  mapM_ (Sound.play devices.audio) m.sounds
  Sound.setGa devices.audio (if m.playing then chargeOf . (.gaTime) <$> m.me.now.ga else Nothing)
  Sound.setGlide devices.audio (m.playing && gliding m.me.now)
  start <- Miso.FFI.now
  let previews = case m.page of
        Maps _ | not m.playing, m.menuPages > 0 -> Just (map preview (mapsInOrder (Map.elems m.maps)))
        _notShown -> Nothing
      preview g = Render.Preview{canvasId = previewId g.file, sees = overview (start / 1000) g.mapLevel}
  forM_ w.scene $ \scene -> Render.draw scene previews (frame m)
  end <- Miso.FFI.now
  showLive m
  Net.tell devices.sent m
  pure (end - start)
  where
    m = w.now

remember :: Devices -> Model -> Model -> IO ()
remember devices before m = do
  unless (m.options `same` before.options) $ applyOptions devices.input m.options >> Sound.setVolume devices.audio m.options.volume >> Storage.saveOptions m.options
  unless (m.maps `same` before.maps) $ forM_ (Map.lookup m.mapName m.maps) $ \g -> do
    Storage.save ("runs." <> ms g.file) g.runs
    unless (any ((`same` g.best) . (.best)) (Map.lookup m.mapName before.maps)) $ mapM_ (background . saveRun (ms g.file) . Storage.runToText) g.best
  when (m.bestScore /= before.bestScore) $ Storage.save "best.infinite" m.bestScore
  when (m.page /= before.page) $ sequence_ [Input.captureKeys devices.input | Rebinding _ <- [m.page]]

-- | Works something out in between the frames.
gradually :: a -> IO a
gradually x = go (Nothing : (x `seq` [Just x]))
  where
    go steps =
      workOn 3 steps >>= \case
        Just done : _ -> pure done
        rest -> threadDelay 4000 >> go rest

-- | Works on a map's best run in between the frames, as a long one takes a while, and then saves it.
saveRun :: MisoString -> [MisoString] -> IO ()
saveRun file steps =
  workOn 2 steps >>= \case
    [text] -> Storage.saveText ("best-run." <> file) =<< compressed text
    rest -> threadDelay 4000 >> saveRun file rest

applyOptions :: Input -> Options -> IO ()
applyOptions input o = do
  Input.configure input (o.sensitivity / 1000) o.bindings
  style <- jsg "document" ! ("documentElement" :: MisoString) ! ("style" :: MisoString)
  forM_ (schemeOf o) $ \(role, colour) -> call_ style "setProperty" (ms ("--" <> T.toLower (show role)), ms (toHex colour))

part :: Devices -> Model -> MisoString -> (Model -> a) -> (a -> View World () a Msg) -> Component World () a Msg
part devices start name pick view = (component (pick start) (update devices name pick) view){Miso.mount = Just Mounted}

-- | What the player sees.
frame :: Model -> Render.Frame
frame m =
  (seenBy m.options m.course m.me (sinceTick m))
    { Render.view = if m.playing then uncurry look m.camera else look m.me.now.yaw m.me.now.pitch
    , Render.others =
        [ Render.Ghost{name = ms g.name, feet = partWay g.body.before.pos g.body.now.pos part, sees = seenBy m.options m.course g.body part}
        | g <- [g | Just r <- [m.room], g <- Map.elems r.others, isHere m g] <> [g | m.options.showBest, Just g <- [m.run.rival]]
        , let part = g.time - fromIntegral g.body.played + 1
        ]
    , Render.way = snd <$> (pickedWay =<< m.guide)
    }

-- | What someone sees on a course, who is so far from the last tick to the next one.
seenBy :: Options -> Course -> Ghosts.Body -> Double -> Render.Frame
seenBy options course body part =
  Render.Frame
    { level = course.level
    , levelNumber = course.number
    , picked = course.number > 0
    , player
    , options
    , eye = partWay (eyePos body.before) (eyePos player) part
    , view = look player.yaw player.pitch
    , crystals = activeCrystals course.level player
    , target = maybe (gaTarget course.level player) (Just . (.gaGoal)) player.ga
    , bhop = (\(ground, at) -> (ground, (fromIntegral (body.played - at) - 1 + part) * tickDt)) <$> body.bhop
    , others = []
    , way = Nothing
    }
  where
    player = body.now

-- | Respawns jump; the rest is interpolated.
partWay :: Vec -> Vec -> Double -> Vec
partWay a b t = if norm (b - a) > 3 then b else a + t *^ (b - a)

main :: IO ()
main = do
  installShaders
  params <- newJS "URLSearchParams" [jsg "location" ! ("search" :: MisoString)]
  let param name = fromJSValUnchecked =<< call params "get" [name :: MisoString]
  maybe (play =<< param "play") preview =<< param "preview"

-- | Only a picture of one of the maps, for links to the game: web/link-preview.mjs saves it.
preview :: MisoString -> IO ()
preview file = do
  source <- maybe "" fst <$> fetchMap file
  forM_ (parseMap source) $ \mapLevel -> do
    let shown = overview 0 mapLevel
    made <- Render.setup (colourOf (schemeOf shown.options)) =<< body
    forM_ made $ \scene -> do
      -- By then, everything has dissolved into the level.
      threadDelay 2000000
      url <- Render.picture scene shown
      image <- newJS "Image" ()
      setField image "src" url
      call_ body "append" [image]

-- | A map as a preview shows it after some seconds: past the start to the next checkpoint, from behind and above,
-- from the side where nothing is in the way. If there is none, from the start itself. The camera sways around what
-- it looks at.
overview :: Double -> Level -> Render.Frame
overview seconds level = (seenBy options course (bodyOf (newPlayer level)) 1){Render.eye, Render.view = look (yawTo d) (asin d.y), Render.target = Nothing}
  where
    options = (defaultOptions False){fov = 73, rain = False}
    course = Course{number = 1, level, routes = [], origin = FromFile ""}
    eye = to + rotate (axisAngle up (0.15 * sin (0.4 * seconds))) (from - to)
    d = normalize (to - eye)
    (from, to) = fromMaybe (start + 1.6 *^ up, start + 20 *^ along + up) (find clear [beside (-1), beside 1])
    (start, next) = case map (.cpCentre) level.checkpoints of
      a : b : _ -> (a, b)
      centres -> (sum centres, sum centres)
    along = normOr (V3 0 0 (-1)) (horizontal (next - start))
    beside side = (start - 14 *^ along + (13 * side) *^ cross along up + 11 *^ up, start + 20 *^ along + 2 *^ up)
    clear (place, _) = lineOfSight level place (start + up)

-- | The game. It opens on the menu, or on the map that the link names.
play :: Maybe MisoString -> IO ()
play linked = do
  audio <- Sound.new
  phone <- flip prop "matches" =<< call (jsg "window") "matchMedia" ["(pointer: coarse)" :: MisoString]
  input <- Input.install phone
  options <- Storage.loadOptions (defaultOptions phone)
  applyOptions input options
  bestScore <- fromMaybe 0 <$> Storage.load "best.infinite"
  moved <- newEmptyMVar
  jobs <- newIORef (0, [])
  made <- newIORef []
  sent <- newIORef Nothing
  link <- prop (jsg "location") "href"
  seed <- mkStdGen . fromInteger . round <$> (fromJSValUnchecked =<< call (jsg "Date") "now" () :: IO Double)
  canSave <- Storage.works
  (maps, readings) <- unzip <$> (mapM loadMap . filter (".map" `Miso.String.isSuffixOf`) =<< filesIn "maps")
  let menu = foldr addMap (initialModel phone options seed bestScore){canSave, page = maybe (Maps Nothing) (const Multiplayer) secret, room, problem} maps
      problem = "The maps didn't load." <$ guard (null maps)
      start = maybe menu (\file -> (playMap file menu){page = Invited}) (mfilter (`Map.member` menu.maps) (fromMisoString <$> linked))
      -- 122 random bits. What is shorter could be guessed.
      secret = mfilter ((== 36) . Miso.String.length) (Just (Miso.String.drop 6 (snd (Miso.String.breakOn "#room=" link))))
      room = Room{link = fromMisoString link, copied = False, others = Map.empty} <$ secret
      devices = Devices{input, audio, sent, moved, jobs, made}
      startReading sink = mapM_ ($ sink) readings >> sink (Change (\m -> m{menuPages = 1}))
      page = part devices start "page" (\m -> (shownPage m, m.menuPages)) (viewPage (\name pick view -> name +> part devices start name pick view))
  void (forkIO (makeMaps devices))
  startAppWithContext
    (Map.insert "input" Miso.BUBBLE defaultEvents)
    World{now = start, told = start, scene = Nothing}
    page{Miso.subs = [browserSub devices, \sink _ -> startReading sink] <> [\sink _ -> Net.enter sent (sink . Heard) s | Just s <- [secret]]}

-- | A map with its saved runs, and what is left to do with it once the menu is there: to read its level, and to watch it
-- in development.
loadMap :: MisoString -> IO (GameMap, (Msg -> IO ()) -> IO ())
loadMap file = do
  (text, dev) <- fromMaybe ("", False) <$> fetchMap file
  runs <- Storage.load ("runs." <> file)
  -- Older versions of the game saved only the times, or only the best one.
  times <- Storage.load ("runs." <> file)
  best <- Storage.load ("best." <> file)
  bestRun <- (traverse decompressed =<< Storage.loadText ("best-run." <> file)) `orElse` pure Nothing
  let name = fromMisoString file
      about = fromRight emptyLevel (parseAbout text)
      level = parseMap text
      older = [Run{seconds, date = ""} | seconds <- fromMaybe (maybeToList best) times]
  -- Now, as a call to JS can't be stopped and then go on.
  evaluateWHNF_ text
  pure
    ( GameMap{file = name, about, mapLevel = fromRight about level, runs = fromMaybe older runs, best = logFromText =<< bestRun}
    , \sink -> do
        whenLeftM_ (gradually level) (sink . Change . mapProblem name)
        when dev (background (watchMap file text sink))
    )

-- | A map's text, and whether the server marked it as served for development.
fetchMap :: MisoString -> IO (Maybe (Text, Bool))
fetchMap file = (`orElse` pure Nothing) $ do
  response <- fetch ("maps/" <> file) ["cache" := ("no-store" :: MisoString)]
  ok <- prop response "ok"
  headers <- response ! ("headers" :: MisoString)
  dev <- fromJSValUnchecked =<< call headers "has" ["X-Mparkour-Dev" :: MisoString]
  source <- fromJSValUnchecked =<< contents response "text"
  pure (if ok then Just (source, dev) else Nothing)

-- | In development, polls a map, whose text is this now, and sends its changes.
watchMap :: MisoString -> Text -> (Msg -> IO ()) -> IO ()
watchMap file old sink = do
  threadDelay 250000
  fetchMap file >>= \case
    Just (new, _) | new /= old -> sink (Change (changeMap (fromMisoString file) new)) >> watchMap file new sink
    _same -> watchMap file old sink

#ifdef wasm32_HOST_ARCH
-- | web/index.html calls this once the module is loaded.
foreign export javascript "start" main :: IO ()
#endif
