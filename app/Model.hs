-- | The game around the sim, with no IO: its clock, the menu's page and the options.
-- Each frame runs the fixed-rate sim up to the frame's time.
module Model (
  Model (..),
  Page (..),
  Course (..),
  GameMap (..),
  Run (..),
  Guide (..),
  Room (..),
  initialModel,
  inRoom,
  isHere,
  goTo,
  restart,
  playMap,
  invite,
  startInfinite,
  startProcedural,
  newNumber,
  mapsInOrder,
  picked,
  addMap,
  addRun,
  changeMap,
  mapProblem,
  respond,
  nextFrame,
  worked,
  levelOf,
  gliding,
  pickedWay,
) where

import Control.Applicative ((<|>))
import Control.Monad ((<$!>))
import Data.Function (on)
import Data.Ix (range)
import Data.List (partition, sortOn, (!?))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Strict qualified as Map.Strict
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import FrameStats (Fps, FrameStats, countFrame, noFps, noFrames)
import FrameStats qualified
import Input (Raw (..), RawKind (..))
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings
import Mparkour.Config (glideFallSpeed, tickDt, tickMs)
import Mparkour.Feedback (Try, mistake, noTry, watch)
import Mparkour.Ghosts (Ghost (..), Log (..), Origin (..), Start (..), follow, record, standing)
import Mparkour.Infinite (Infinite (..), inFront, keepAhead, newInfinite)
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Procedural (Making (..), Recipe (..), Stage (..), buildMap, portionOf)
import Mparkour.Sim
import Mparkour.Ways (Route (way), waysThrough)
import Sound (Sound (..))
import Storage (Options (..))
import System.Random (StdGen, mkStdGen, randomR)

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
  , fps :: Fps
  , frames :: FrameStats
  , drawMs :: Double
  , options :: Options
  , phone :: Bool
  , page :: Page
  , maps :: Map MisoString GameMap
  -- ^ By file name. They load once the menu is there.
  , mapName :: MisoString
  -- ^ The file being played, or before the infinite mode. Empty before the first and on a
  --     procedural map.
  , walked :: Double
  -- ^ Since the last footstep, in metres.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  , course :: Course
  , infinite :: Maybe Infinite
  , seed :: StdGen
  -- ^ For the next random course.
  , making :: Maybe [Making]
  -- ^ The procedural map that the player waits for: how far it is, and after each step of work.
  , loaded :: Double
  -- ^ How full its loading bar is, up to 1. It follows the work, which goes in leaps.
  , guide :: Maybe Guide
  -- ^ For the player who asks for the fastest way.
  , try :: Try
  , wrong :: Maybe String
  -- ^ What was the most off when the player last failed at a way.
  , room :: Maybe Room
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
  | -- | The infinite mode, and procedural maps.
    Procedural
  | Multiplayer
  | Settings
  | -- | The controls, waiting for a new key for a command.
    Rebinding Command
  | -- | The controls or the settings, asking whether to reset them.
    ConfirmReset Page
  | -- | None: playing starts once the browser locks the pointer.
    Starting
  | -- | None: the map of a link is ready, and a click starts it. Browsers only lock the pointer after one.
    Invited
  deriving stock (Eq)

-- | The course being played, numbered per load (levels can't be compared).
data Course = Course
  { number :: Int
  , level :: Level
  , routes :: [Route]
  -- ^ On a procedural map the ways that its sections are made around.
  , origin :: Origin
  }

instance Eq Course where
  a == b = a.number == b.number

-- | The ways through a section.
data Guide = Guide
  { place :: (Int, Int, GaCurve)
  -- ^ The number of the course, that of the checkpoint, and how GA flies.
  , ways :: [[Route]]
  -- ^ What is known now, and after each step of work.
  , choice :: Int
  -- ^ Which one the player looks at.
  }

-- | A room to play in with others.
data Room = Room
  { link :: MisoString
  -- ^ Whoever has it can join.
  , copied :: Bool
  , mine :: Log
  , others :: Map MisoString Ghost
  -- ^ By their ids.
  }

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
    , fps = noFps
    , frames = noFrames
    , drawMs = 0
    , options
    , phone
    , page = Maps Nothing
    , maps = Map.empty
    , mapName = mempty
    , walked = 0
    , bhop = Nothing
    , course = Course 0 emptyLevel [] (FromFile "")
    , infinite = Nothing
    , seed
    , making = Nothing
    , loaded = 0
    , guide = Nothing
    , try = noTry
    , wrong = Nothing
    , room = Nothing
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
startOver m = inRoom (\r -> r{mine = Log start{number = r.mine.start.number + 1} mempty}) m{prev = p, cur = p, bhop = Nothing, try = noTry, wrong = Nothing}
  where
    p = standing m.course.level start
    start = Start{number = 0, origin = m.course.origin, yaw = m.cur.yaw, pitch = m.cur.pitch, held = Set.delete GA m.cur.held}

-- | Changes the room, if there is one. At once, as it changes in every frame: a change left for later
-- would keep the frame before it in memory.
inRoom :: (Room -> Room) -> Model -> Model
inRoom f m = m{room = f <$!> m.room}

-- | Whether a ghost is on the course that is played here.
isHere :: Model -> Ghost -> Bool
isHere m g = picked m && g.heard.start.origin == m.course.origin

moveGhosts :: Double -> Model -> Model
moveGhosts elapsed m = inRoom (\r -> r{others = Map.Strict.map (\g -> follow elapsed (if isHere m g then Just (levelOf m) else Nothing) g) r.others}) m

-- | Starts the course that someone else is on.
goTo :: Origin -> Model -> Model
goTo = \case
  FromFile file -> playMap (ms file)
  Endless yaw number -> startEndless yaw number
  Made recipe -> \m -> startProcedural m{options = m.options{recipe}}

-- | Starts a map, by its file name, from its first checkpoint.
playMap :: MisoString -> Model -> Model
playMap file m = maybe m (\g -> restart (setLevel g.mapLevel m{mapName = file, infinite = Nothing, problem = Nothing})) (Map.lookup file m.maps)

-- | Has a map ready to start, or opens the menu if it didn't load.
invite :: MisoString -> Model -> Model
invite file m
  | Map.member file m.maps = (playMap file m){page = Invited}
  | otherwise = m{page = Maps Nothing}

-- | Starts making a map from the player's options. It is played once all of it is there.
startProcedural :: Model -> Model
startProcedural m = m{making = Just (buildMap (curveOf m) m.options.recipe), loaded = 0}

-- | Another procedural map with the same options.
newNumber :: Model -> Model
newNumber m = m{seed = later, options = m.options{recipe = m.options.recipe{mapNumber}}}
  where
    (mapNumber, later) = randomR (1, 999999) m.seed

startInfinite :: Model -> Model
startInfinite = newCourse

-- | Another infinite course, which starts the way the player looks. In a room a reset keeps the
-- course, so that the players stay together.
newRun :: Model -> Model
newRun m = (if isJust m.room then startOver m else newCourse m){lastScore = Just m.cur.checkpoint}

newCourse :: Model -> Model
newCourse m = startEndless m.cur.yaw number m{seed = later}
  where
    (number, later) = randomR (1, 999999999) m.seed

startEndless :: Double -> Int -> Model -> Model
startEndless yaw number m = startOver (setCourse (Endless yaw number) infinite.level [] m){infinite = Just infinite, lastScore = Nothing}
  where
    infinite = inFront (newInfinite yaw (mkStdGen number))

-- | Whether the player has picked a map or the infinite mode.
picked :: Model -> Bool
picked m = m.course.number > 0

setLevel :: Level -> Model -> Model
setLevel level m = setCourse (FromFile (fromMisoString m.mapName)) level [] m

setCourse :: Origin -> Level -> [Route] -> Model -> Model
setCourse origin level routes m = m{course = Course (m.course.number + 1) level routes origin}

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
  [] | isJust m0.making -> takeInput t raws m0
  [] ->
    seekWays . moveGhosts frameMs . grow . runTicks maxTicksPerFrame $
      m1
        { lastFrame = Just t
        , camera
        , fps = countFrame t m0.fps
        , frames = if m0.options.showFrames then FrameStats.record t m0.drawMs m0.frames else noFrames
        }
  where
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = takeInput t raws m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock}

-- | After some work on the procedural map. Once all of it is there, it starts.
worked :: [Making] -> Model -> Model
worked progress m = case progress of
  _ | isNothing m.making -> m
  [whole] -> restart (setCourse (Made m.options.recipe) whole.soFar.level (map (.route) (reverse whole.made)) m{making = Nothing, mapName = mempty, infinite = Nothing, problem = Nothing})
  now : _ -> m{making = Just progress, loaded = lerp m.loaded (portionOf m.options.recipe now) 0.1}
  [] -> m

-- | A frame's work on the ways to the next checkpoint.
seekWays :: Model -> Model
seekWays m
  | not (m.options.showWays && m.playing) = m{guide = Nothing}
  | otherwise = case m.guide of
      Just g | g.place == place -> m{guide = Just g{ways = onward 6 g.ways}}
      -- A section of a procedural map is made around a way through it.
      _elsewhere -> m{guide = Just Guide{place, ways = maybe (waysThrough level m.cur.checkpoint) (\r -> [[r]]) (m.course.routes !? m.cur.checkpoint), choice = 0}}
  where
    level = levelOf m
    place = (m.course.number, m.cur.checkpoint, level.gaCurve)
    onward n = \case
      _ : later@(_ : _) | n > (0 :: Int) -> onward (n - 1) later
      ways -> ways

-- | The way that the player looks at, by its place in the list.
pickedWay :: Guide -> Maybe (Int, Route)
pickedWay g = (\i -> (i,) <$> known !? i) =<< if null known then Nothing else Just (g.choice `mod` length known)
  where
    known = concat (take 1 g.ways)

-- | What the input until a time does, before the ticks that it is for.
takeInput :: Double -> [Raw] -> Model -> Model
takeInput t raws m = foldl' (takeRaw t) m raws

takeRaw :: Double -> Model -> Raw -> Model
takeRaw t m r = case r.rawKind of
  LockChanged True -> m{playing = True, page = Maps Nothing}
  LockChanged False ->
    pend (map (now . Release) (range (minBound, maxBound))) m{playing = False, making = Nothing, page = if isJust m.making then Procedural else if m.page == Starting then Maps Nothing else m.page}
  _ | isJust m.making -> m
  Restarted -> restart m
  WaysToggled -> m{options = m.options{showWays = not m.options.showWays}, wrong = Nothing}
  WayPicked -> m{guide = (\g -> g{choice = g.choice + 1}) <$> m.guide, wrong = Nothing}
  Captured chord -> case m.page of
    Rebinding c -> m{page = Controls, options = m.options{bindings = bind c chord m.options.bindings}}
    _other -> m{page = Controls}
  Tapped a
    | m.playing -> pend [now (Press a), later tickMs (Release a)] m
    | otherwise -> m
  RawEvent (Skip _) | isJust m.infinite -> m
  RawEvent k
    | m.playing -> pend (map now (if m.options.toggleGa then toggled k else [k])) m
    | otherwise -> m
  where
    pend events m' = m'{pending = m'.pending ++ events}
    now = later 0
    later delay = Event (runTime + delay) r.rawYaw r.rawPitch
    -- The input's time on the run clock; never in a tick that already ran.
    runTime = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))
    -- With a toggled GA, the next press lets go of it instead.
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
  judge m now . afterTick m now . inRoom (\r -> r{mine = record now r.mine}) $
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

-- | Follows the player's try, and once it fails, says what was the most off about it. Takes the game before
-- the tick, the tick's events, and the game after it.
judge :: Model -> [Event] -> Model -> Model
judge before now m
  | failed before now m = m{try = noTry, wrong = (told =<< pickedWay =<< before.guide) <|> before.wrong}
  | m.cur.checkpoint /= before.cur.checkpoint = m{try = noTry, wrong = Nothing}
  | otherwise = m{try}
  where
    try = watch before.simTick now before.cur m.cur before.try
    told (_, r) = mistake (levelOf before) before.cur.checkpoint r.way before.simTick try

-- | Whether a tick put the player back at a checkpoint.
failed :: Model -> [Event] -> Model -> Bool
failed before now m = m.cur.deaths > before.cur.deaths || any ((== Respawn) . (.evKind)) now

-- | In infinite mode a reset ends the run. Takes the game before the tick, the tick's events, and the game after it.
afterTick :: Model -> [Event] -> Model -> Model
afterTick before now m = case m.infinite of
  Just _
    | failed before now m -> newRun m
    | otherwise -> m{bestScore = max m.bestScore m.cur.checkpoint}
  _other -> m

-- | An infinite course grows where nobody on it can see it.
grow :: Model -> Model
grow m = case m.infinite of
  Just i -> m{infinite = Just longer, course = m.course{level = longer.level}}
    where
      longer = foldl' (flip keepAhead) i (m.cur.pos : [g.now.pos | Just r <- [m.room], g <- Map.elems r.others, isHere m g])
  Nothing -> m

-- | The level that the sim plays. Infinite courses are made for the default GA curve.
levelOf :: Model -> Level
levelOf m
  | isJust m.infinite = m.course.level
  | otherwise = m.course.level{gaCurve = curveOf m}

-- | In a room everyone plays by the same rules.
curveOf :: Model -> GaCurve
curveOf m = if isJust m.room then defaultGaCurve else m.options.curve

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
