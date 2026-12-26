-- | The game around the sim, with no IO: its clock, the menu's page and the options.
-- Each frame runs the fixed-rate sim up to the frame's time.
module Model (
  Model (..),
  Page (..),
  Course (..),
  GameMap (..),
  Run (..),
  initialModel,
  restart,
  playMap,
  startInfinite,
  mapsInOrder,
  picked,
  addMap,
  addRun,
  changeMap,
  mapProblem,
  respond,
  nextFrame,
  levelOf,
  gliding,
) where

import Data.Function (on)
import Data.Ix (range)
import Data.List (partition, sortOn)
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
  , prev :: PlayerState
  , cur :: PlayerState
  , simTick :: Int
  , simClock :: Double
  -- ^ The sim's time in ms; stops while paused.
  , pending :: [Event]
  , lastFrame :: Maybe Double
  , camera :: (Double, Double)
  -- ^ The yaw and pitch of the look now.
  , alpha :: Double
  , fps :: Double
  -- ^ The average of the last whole second, so that it stays long enough to read.
  , fpsSince :: Double
  -- ^ When the second being counted began, in ms.
  , fpsFrames :: Int
  -- ^ The frames in it so far.
  , frames :: FrameStats
  , drawMs :: Double
  , options :: Options
  , phone :: Bool
  , page :: Page
  , maps :: Map MisoString GameMap
  -- ^ By file name. They load once the menu is there.
  , mapName :: MisoString
  -- ^ The file being played, or before the infinite mode. Empty before the first.
  , walked :: Double
  -- ^ Since the last footstep, in metres.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  , course :: Course
  , infinite :: Maybe Infinite
  , seed :: StdGen
  -- ^ For the next infinite course.
  , lastScore :: Maybe Int
  -- ^ The checkpoints reached in the last infinite run, and the most in any.
  , bestScore :: Int
  , problem :: Maybe MisoString
  -- ^ What the player should know about, like why the latest map didn't load.
  , canSave :: Bool
  -- ^ Whether the browser lets the game remember anything.
  , sounds :: [Sound]
  -- ^ To play with the next frame.
  , planned :: [Model -> Model]
  -- ^ What the next frames do instead of moving and drawing the game.
  }

-- | What the menu shows.
data Page
  = Controls
  | -- | The maps, with the file name of the one whose details the player opened.
    Maps (Maybe MisoString)
  | Settings
  | -- | The controls, waiting for a new key for a command.
    Rebinding Command
  | -- | The controls or the settings, asking whether to reset them.
    ConfirmReset Page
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
  , runs :: [Run]
  -- ^ The completed ones, newest first.
  }

-- | A completed run: how long it took, and when it was finished ("" if that wasn't saved).
data Run = Run {seconds :: Double, date :: String}
  deriving stock (Eq, Show, Read)

-- | Whether the menu shows them the same (levels can't be compared).
instance Eq GameMap where
  (==) = (==) `on` \g -> (g.file, g.mapLevel.levelName, g.mapLevel.description, g.mapLevel.difficulty, g.runs)

-- | The tutorial first, then the easiest.
mapsInOrder :: [GameMap] -> [GameMap]
mapsInOrder = sortOn (\g -> (g.mapLevel.levelName /= "Tutorial", g.mapLevel.difficulty, g.mapLevel.levelName))

initialModel :: Bool -> Options -> StdGen -> Int -> Model
initialModel phone options seed bestScore =
  Model
    { playing = False
    , prev = p0
    , cur = p0
    , simTick = 0
    , simClock = 0
    , pending = []
    , lastFrame = Nothing
    , camera = (0, 0)
    , alpha = 0
    , fps = 0
    , fpsSince = 0
    , fpsFrames = 0
    , frames = noFrames
    , drawMs = 0
    , options
    , phone
    , page = Maps Nothing
    , maps = Map.empty
    , mapName = mempty
    , walked = 0
    , bhop = Nothing
    , course = Course 0 emptyLevel
    , infinite = Nothing
    , seed
    , lastScore = Nothing
    , bestScore
    , problem = Nothing
    , canSave = True
    , sounds = []
    , planned = []
    }
  where
    p0 = newPlayer emptyLevel

-- | The run that was just finished, with the date.
addRun :: String -> Model -> Model
addRun date m = m{maps = Map.adjust (\g -> g{runs = Run{seconds = runSeconds m.cur, date} : g.runs}) m.mapName m.maps}

addMap :: GameMap -> Model -> Model
addMap g m = m{maps = Map.insert g.file g m.maps}

restart :: Model -> Model
restart m = if isJust m.infinite then newRun m else startOver m

-- | Back to the start of the course. The clock, the look and what the player holds go on, but
-- a GA key still held doesn't start one there.
startOver :: Model -> Model
startOver m = m{prev = p, cur = p, bhop = Nothing}
  where
    p = (newPlayer m.course.level){yaw = m.cur.yaw, pitch = m.cur.pitch, held = Set.delete GA m.cur.held}

-- | Starts a map, by its file name, from its first checkpoint.
playMap :: MisoString -> Model -> Model
playMap file m = maybe m (\g -> restart (setLevel g.mapLevel m{mapName = file, infinite = Nothing, problem = Nothing})) (Map.lookup file m.maps)

startInfinite :: Model -> Model
startInfinite m = (newRun m){lastScore = Nothing}

-- | Another infinite course, which starts the way the player looks.
newRun :: Model -> Model
newRun m = startOver (setLevel infinite.level m){infinite = Just infinite, seed = later, lastScore = Just m.cur.checkpoint}
  where
    (now, later) = splitGen m.seed
    infinite = inFront (newInfinite m.cur.yaw now)

-- | Whether the player has picked a map or the infinite mode.
picked :: Model -> Bool
picked m = m.course.number > 0

setLevel :: Level -> Model -> Model
setLevel level m = m{course = Course (m.course.number + 1) level}

-- | Tells the player that a map didn't load, and why.
mapProblem :: MisoString -> MisoString -> Model -> Model
mapProblem file why m = m{problem = Just (ms "The map didn't load: " <> file <> ms ": " <> why)}

-- | Swaps in a new version of a map, or adds it if no version of it loaded before. If it is
-- being played, the place in the run stays unless its checkpoint is gone. If it doesn't load,
-- the course stays.
changeMap :: GameMap -> MisoString -> Model -> Model
changeMap g src m = case parseMap (fromMisoString src) of
  Left err -> mapProblem g.file (ms err) m
  Right level
    | isJust m.infinite || g.file /= m.mapName -> loaded
    | m.cur.checkpoint < length level.checkpoints -> setLevel level loaded
    | otherwise -> restart (setLevel level loaded)
    where
      loaded = m{maps = Map.insertWith (\_ old -> old{mapLevel = level}) g.file g{mapLevel = level} m.maps, problem = Nothing}

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

-- | Changes the game at a time, with the input until then. The next frame is only for the
-- page: a new course or colorscheme takes long to draw.
respond :: Double -> [Raw] -> (Model -> Model) -> Model -> Model
respond t raws f m0 = m{planned = if null m.planned then [id] else m.planned}
  where
    m = takeInput t raws (f m0)

-- | The game at a frame's time, from the input since the last frame and the look now.
nextFrame :: Double -> [Raw] -> (Double, Double) -> Model -> Model
nextFrame t raws camera m0 = case m0.planned of
  f : later -> takeInput t raws (f m0{planned = later})
  [] ->
    runTicks maxTicksPerFrame . countFrame t $
      m1
        { lastFrame = Just t
        , camera
        , frames = if m0.options.showFrames then FrameStats.record t m0.drawMs m0.frames else noFrames
        }
  where
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = takeInput t raws m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock}

-- | Counts a frame for the fps, which change once a second.
countFrame :: Double -> Model -> Model
countFrame t m
  | elapsed >= 1000 = m{fps = 1000 * fromIntegral frames / elapsed, fpsSince = t, fpsFrames = 0}
  | otherwise = m{fpsFrames = frames}
  where
    elapsed = t - m.fpsSince
    frames = m.fpsFrames + 1

-- | What the input until a time does, before the ticks that it is for.
takeInput :: Double -> [Raw] -> Model -> Model
takeInput t raws m0 = foldl' handle m0 raws
  where
    pend = pendAfter 0
    pendAfter delay kinds r m = m{pending = m.pending ++ map (Event (runTime + delay) r.rawYaw r.rawPitch) kinds}
      where
        -- An event's time on the run clock; never in a tick that already ran.
        runTime = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))
    handle m r = case r.rawKind of
      LockChanged True -> m{playing = True, page = Maps Nothing}
      LockChanged False ->
        pend (map Release (range (minBound, maxBound))) r m{playing = False, page = if m.page == Starting then Maps Nothing else m.page}
      Restarted -> restart m
      Captured chord -> m{page = Controls, options = case m.page of Rebinding c -> m.options{bindings = bind c chord m.options.bindings}; _other -> m.options}
      Tapped a
        | m.playing -> pendAfter tickMs [Release a] r (pend [Press a] r m)
        | otherwise -> m
      RawEvent (Skip _) | isJust m.infinite -> m
      RawEvent k
        | m.playing -> pend (if m.options.toggleGa then toggled k else [k]) r m
        | otherwise -> m
      where
        toggled = \case
          Release GA -> []
          Press GA | Set.member GA m.cur.held -> [LetGoGa]
          k -> [k]

-- | The ticks up to the clock, but no more than so many.
runTicks :: Int -> Model -> Model
runTicks n m
  | tickEnd m > m.simClock = m{alpha = m.simClock / tickMs - fromIntegral m.simTick}
  | n == 0 = m{simClock = fromIntegral m.simTick * tickMs, alpha = 0}
  | otherwise = runTicks (n - 1) (runTick m)

tickEnd :: Model -> Double
tickEnd m = fromIntegral (m.simTick + 1) * tickMs

runTick :: Model -> Model
runTick m =
  afterTick m now $
    m
      { prev = m.cur
      , cur = next
      , simTick = m.simTick + 1
      , -- A toggled GA is let go when it ends, so that the next press starts another.
        pending = [Event (tickEnd m) next.yaw next.pitch LetGoGa | m.options.toggleGa, isJust m.cur.ga, isNothing next.ga] <> later
      , walked
      , bhop = if bhopped m.cur next then Just (next.pos.y, m.simTick) else m.bhop
      , sounds = m.sounds <> soundsOf m.cur next <> steps
      }
  where
    (now, later) = partition ((< tickEnd m) . (.evTime)) m.pending
    next = tickPlayer (levelOf m) now m.cur
    (walked, steps) = walk m.walked next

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
