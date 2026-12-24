-- | The game around the sim, with no IO: its clock, the menu's page and the options.
-- Each frame runs the fixed-rate sim up to the frame's time.
module Model (
  Model (..),
  Page (..),
  Course (..),
  GameMap (..),
  initialModel,
  restart,
  playMap,
  startInfinite,
  mapsInOrder,
  changeMap,
  respond,
  nextFrame,
  levelOf,
  gliding,
) where

import Data.Bifunctor (first)
import Data.Function (on)
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import FrameStats (FrameStats, noFrames)
import FrameStats qualified
import Input (Raw (..), RawKind (..))
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings
import Mparkour.Config (glideFallSpeed, tickDt, tickMs)
import Mparkour.Infinite (Infinite (..), inFront, keepAhead, newInfinite)
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Sim
import Sound (Sound (..))
import Storage (Options (..))
import System.Random (StdGen, splitGen)

data Model = Model
  { playing :: Bool
  , started :: Bool
  , prev :: PlayerState
  , cur :: PlayerState
  , simTick :: Int
  , simClock :: Double
  -- ^ Run time in ms; stops while paused.
  , pending :: [Event]
  , lastFrame :: Maybe Double
  , camYaw :: Double
  , camPitch :: Double
  , alpha :: Double
  , fps :: Double
  , frames :: FrameStats
  , drawMs :: Double
  -- ^ How long the last frame took to draw.
  , options :: Options
  , phone :: Bool
  -- ^ The main pointer is a finger: show the touch buttons.
  , page :: Page
  , maps :: Map MisoString GameMap
  -- ^ By file name.
  , mapName :: MisoString
  -- ^ The file name of the map being played. Infinite mode leaves it.
  , walked :: Double
  -- ^ Metres walked since the last footstep.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  , course :: Course
  , infinite :: Maybe Infinite
  -- ^ In infinite mode, where the course comes from.
  , seed :: StdGen
  -- ^ For the next infinite course.
  , lastScore :: Maybe Int
  -- ^ The checkpoints reached in the infinite run that just ended.
  , bestScore :: Int
  -- ^ The most checkpoints reached in an infinite run.
  , mapError :: Maybe MisoString
  -- ^ Why the latest map didn't load; the previous course stays.
  , planned :: [Model -> Model]
  -- ^ What the next frames do instead of moving and drawing the game.
  }

-- | What the menu shows.
data Page
  = MainMenu
  | -- | The maps, with the file name of the one whose details are open.
    Maps (Maybe MisoString)
  | Settings
  | -- | The settings, waiting for a new key for a command.
    Rebinding Command
  | -- | The settings, asking whether to reset them.
    ConfirmReset
  | -- | None: playing starts once the browser locks the pointer.
    Starting
  deriving stock (Eq)

-- | The course being played, numbered per load (levels can't be compared).
data Course = Course {number :: Int, level :: Level}

instance Eq Course where
  a == b = a.number == b.number

-- | A map to choose.
data GameMap = GameMap
  { file :: MisoString
  , mapLevel :: Level
  , picture :: MisoString
  -- ^ Its preview's URL.
  , runs :: [Double]
  -- ^ The times of the completed runs in seconds, newest first.
  }

-- | Whether the menu shows them the same (levels can't be compared).
instance Eq GameMap where
  (==) = (==) `on` \g -> (g.file, g.mapLevel.levelName, g.mapLevel.description, g.mapLevel.difficulty, g.runs)

-- | The easiest first.
mapsInOrder :: Model -> [GameMap]
mapsInOrder m = sortOn (\g -> (g.mapLevel.difficulty, g.mapLevel.levelName)) (Map.elems m.maps)

-- | Starts with the first map.
initialModel :: NonEmpty GameMap -> Bool -> Options -> StdGen -> Int -> Model
initialModel (firstMap :| others) phone options seed bestScore =
  Model
    { playing = False
    , started = False
    , prev = p0
    , cur = p0
    , simTick = 0
    , simClock = 0
    , pending = []
    , lastFrame = Nothing
    , camYaw = 0
    , camPitch = 0
    , alpha = 0
    , fps = 0
    , frames = noFrames
    , drawMs = 0
    , options
    , phone
    , page = MainMenu
    , maps = Map.fromList [(g.file, g) | g <- firstMap : others]
    , mapName = firstMap.file
    , walked = 0
    , bhop = Nothing
    , course = Course 0 level
    , infinite = Nothing
    , seed
    , lastScore = Nothing
    , bestScore
    , mapError = Nothing
    , planned = []
    }
  where
    level = firstMap.mapLevel
    p0 = newPlayer level

restart :: Model -> Model
restart m
  | isJust m.infinite = newRun m
  | otherwise = m{prev = p, cur = p, simTick = 0, simClock = 0, pending = [], bhop = Nothing}
  where
    p = newPlayer m.course.level

-- | Starts a map, by its file name, from its first checkpoint.
playMap :: MisoString -> Model -> Model
playMap file m = maybe m (\g -> restart (setLevel g.mapLevel m{mapName = file, infinite = Nothing, mapError = Nothing})) (Map.lookup file m.maps)

startInfinite :: Model -> Model
startInfinite m = (newRun m){lastScore = Nothing}

-- | Another infinite course, which starts the way the player looks. The clock and what the
-- player holds go on.
newRun :: Model -> Model
newRun m = (setLevel infinite.level m){infinite = Just infinite, seed = later, lastScore = Just m.cur.checkpoint, prev = p, cur = p, bhop = Nothing}
  where
    (now, later) = splitGen m.seed
    infinite = inFront (newInfinite m.cur.yaw now)
    p = (newPlayer infinite.level){yaw = m.cur.yaw, pitch = m.cur.pitch, held = m.cur.held}

-- | Another course.
setLevel :: Level -> Model -> Model
setLevel level m = m{course = Course (m.course.number + 1) level}

-- | Swaps in a new version of a map, by its file name. If it is being played, the place in
-- the run stays unless its checkpoint is gone. If it doesn't load, the course stays.
changeMap :: MisoString -> MisoString -> Model -> Model
changeMap file src m = case parseMap (fromMisoString src) of
  Left err -> m{mapError = Just (ms err)}
  Right level
    | isJust m.infinite || file /= m.mapName -> loaded
    | m.cur.checkpoint < length level.checkpoints -> setLevel level loaded
    | otherwise -> restart (setLevel level loaded)
    where
      loaded = m{maps = Map.adjust (\g -> g{mapLevel = level}) file m.maps, mapError = Nothing}

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

-- | Changes the game on the player's word, at a time and with the input until then. The next
-- frame is only for the page: a new course or colorscheme takes long to make and draw.
respond :: Double -> [Raw] -> (Model -> Model) -> Model -> Model
respond t raws f m0 = m{planned = if null m.planned then [id] else m.planned}
  where
    m = takeInput t raws (f m0)

-- | Moves the game on to a frame's time, or does what is planned for the frame.
nextFrame :: Double -> [Raw] -> (Double, Double) -> Model -> (Model, [Sound])
nextFrame t raws camera m = case m.planned of
  f : later -> (takeInput t raws (f m{planned = later}), [])
  [] -> stepFrame t raws camera m

-- | The game at a frame's time, from the input since the last one and the look now
-- (yaw and pitch), and the sounds it makes on the way.
stepFrame :: Double -> [Raw] -> (Double, Double) -> Model -> (Model, [Sound])
stepFrame t raws (camYaw, camPitch) m0 =
  runTicks
    m1
      { lastFrame = Just t
      , camYaw
      , camPitch
      , fps = if frameMs > 0 then 0.95 * m0.fps + 0.05 * (1000 / frameMs) else m0.fps
      , frames = if m0.options.showFrames then FrameStats.record t m0.drawMs m0.frames else noFrames
      }
  where
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = takeInput t raws m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock}

-- | What the input until a time does, before the ticks that it is for.
takeInput :: Double -> [Raw] -> Model -> Model
takeInput t raws m0 = foldl' handle m0 raws
  where
    -- An event's time on the run clock; never in a tick that already ran.
    runTime m r = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))
    handle m r = case r.rawKind of
      LockChanged True -> m{playing = True, started = True, page = MainMenu}
      LockChanged False ->
        m{playing = False, page = if m.page == Starting then MainMenu else m.page, pending = m.pending ++ [Event (runTime m r) r.rawYaw r.rawPitch (Release a) | a <- Set.toList m.cur.held]}
      Restarted -> restart m
      Captured chord -> m{page = Settings, options = case m.page of Rebinding c -> m.options{bindings = bind c chord m.options.bindings}; _other -> m.options}
      RawEvent k
        | m.playing -> m{pending = m.pending ++ map (Event (runTime m r) r.rawYaw r.rawPitch) (if m.options.toggleGa then toggled k else [k])}
        | otherwise -> m
      where
        -- After a launch the sim still holds GA, so let go before pressing again.
        toggled = \case
          Release GA -> []
          Press GA -> Release GA : [Press GA | isNothing m.cur.ga]
          k -> [k]

-- | Runs the ticks that are due.
runTicks :: Model -> (Model, [Sound])
runTicks m0 = first interpolated (go maxTicksPerFrame m0)
  where
    go n m
      | tickEnd m > m.simClock = (m, [])
      | n == 0 = (m{simClock = fromIntegral m.simTick * tickMs}, [])
      | otherwise = let (m', sounds) = runTick m in (sounds <>) <$> go (n - 1) m'
    interpolated m = m{alpha = clamp01 ((m.simClock - fromIntegral m.simTick * tickMs) / tickMs)}

tickEnd :: Model -> Double
tickEnd m = fromIntegral (m.simTick + 1) * tickMs

runTick :: Model -> (Model, [Sound])
runTick m =
  ( afterTick m now $
      m
        { prev = m.cur
        , cur = next
        , simTick = m.simTick + 1
        , pending = later
        , walked
        , bhop = if bhopped m.cur next then Just (next.pos.y, m.simTick) else m.bhop
        , maps = if finished then Map.adjust (\g -> g{runs = runSeconds next : g.runs}) m.mapName m.maps else m.maps
        }
  , soundsOf m.cur next <> steps
  )
  where
    (now, later) = partition ((< tickEnd m) . (.evTime)) m.pending
    next = tickPlayer (levelOf m) now m.cur
    (walked, steps) = walk m.walked next
    finished = isNothing m.cur.finishedAt && isJust next.finishedAt

-- | In infinite mode a reset ends the run, and the course grows where the player can't see
-- it. Takes the game before the tick, the tick's events, and the game after it.
afterTick :: Model -> [Event] -> Model -> Model
afterTick before now m = case m.infinite of
  Just i
    | m.cur.deaths > before.cur.deaths || any ((== Respawn) . (.evKind)) now -> newRun m
    | otherwise ->
        let longer = keepAhead m.cur.pos i
         in m{infinite = Just longer, course = Course m.course.number longer.level, bestScore = max m.bestScore m.cur.checkpoint}
  _other -> m

-- | The level that the sim plays. Infinite courses are made for the default GA curve.
levelOf :: Model -> Level
levelOf m
  | isJust m.infinite = m.course.level
  | otherwise = m.course.level{gaCurve = m.options.curve}

soundsOf :: PlayerState -> PlayerState -> [Sound]
soundsOf before after
  | after.deaths > before.deaths = [Death]
  | otherwise =
      [Launch (chargeOf g.gaTime) | isNothing after.ga, after.boost > 0, Just g <- [before.ga]]
        ++ [Bhop | bhopped before after]
        ++ [OrbPickup | Set.size after.collected > Set.size before.collected]
        ++ [if isJust after.finishedAt then CourseFinished else CheckpointReached | after.checkpoint > before.checkpoint]

-- | One tick of walking: the metres since the last footstep, and a footstep
-- when they make a stride. Standing still or leaving the ground leaves half a
-- stride, so that the first step comes soon after setting off.
walk :: Double -> PlayerState -> (Double, [Sound])
walk walked p
  | not p.grounded || isJust p.ga || speed < 0.5 = (stride / 2, [])
  | walked' < stride = (walked', [])
  | otherwise = (walked' - stride, [Footstep volume])
  where
    speed = norm (horizontal p.vel)
    walked' = walked + speed * tickDt
    (stride, volume) = if p.crouched then (1.5, 0.03) else (2, 0.06)

gliding :: PlayerState -> Bool
gliding p = Set.member Jump p.held && not p.grounded && isNothing p.ga && p.vel.y <= 1e-6 - glideFallSpeed
