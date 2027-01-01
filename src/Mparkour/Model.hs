{-# LANGUAGE DuplicateRecordFields #-}

-- | The game around the sim, with no IO: its clock, the menu's page and the options.
-- Each frame runs the fixed-rate sim up to the frame's time.
module Mparkour.Model where

import Data.Map qualified as Map
import Data.Map.Strict qualified as Map.Strict
import Data.Set qualified as Set
import Mparkour.Bindings
import Mparkour.Feedback
import Mparkour.FrameStats
import Mparkour.Ghosts
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Options
import Mparkour.Prelude
import Mparkour.Procedural
import Mparkour.Sim
import Mparkour.Track (Track (..))
import Mparkour.Ways (Route (way), waysThrough)
import Relude.Extra.Tuple (traverseToSnd)
import System.Random (StdGen, randomR)

data Model = Model
  { playing :: Bool
  , me :: Body
  , run :: Attempt
  , simTick :: Int
  , simClock :: Double
  -- ^ The sim's time in ms; stops while paused.
  , pending :: [Event]
  , lastFrame :: Maybe Double
  , camera :: (Double, Double)
  -- ^ The yaw and pitch of the look now.
  , fps :: Fps
  , frames :: FrameStats
  , menuPages :: Int
  -- ^ How many of the menu's pages are filled, besides the open one. 0 until all levels are read, so that the menu is
  -- there fast. Then one more in each frame.
  , previewClock :: Double
  -- ^ The time of the maps' previews in ms. It stops while they are hidden: they show their last picture when they come back.
  , options :: Options
  , phone :: Bool
  , page :: Page
  , maps :: Map Text GameMap
  -- ^ By file name.
  , mapName :: Text
  -- ^ The file being played. Empty before the first and on a procedural map.
  , walked :: Double
  -- ^ Since the last footstep, in metres.
  , course :: Course
  , seed :: StdGen
  -- ^ For the next random course.
  , making :: Maybe Making
  -- ^ The procedural map that the player waits for.
  , next :: [Making]
  -- ^ The next infinite courses. Their starts are made ahead, so that runs can start on them at once.
  , loaded :: Double
  -- ^ How full its loading bar is, up to 1. It follows the work, which goes in leaps.
  , guide :: Maybe Guide
  -- ^ For the player who asks for the fastest way.
  , room :: Maybe Room
  , lastScore :: Maybe Int
  -- ^ The checkpoints reached in the last infinite run, and the most in any.
  , bestScore :: Int
  , problem :: Maybe Text
  -- ^ What the player should know about, like why the latest map didn't load.
  , canSave :: Bool
  -- ^ Whether the browser lets the game remember anything.
  , sounds :: [Sound]
  -- ^ To play with the next frame.
  , planned :: [Model -> Model]
  -- ^ What the next frames do instead of moving and drawing the game.
  }

-- | What starts anew with each run, besides the player's 'Body'.
data Attempt = Attempt
  { mine :: Log
  -- ^ What the player does.
  , rival :: Maybe Ghost
  -- ^ The best run on the map, to race.
  , try :: Try
  , wrong :: Maybe Text
  -- ^ What was the most off when the player last failed at a way.
  }

-- | What the menu shows.
data Page
  = Controls
  | -- | The maps, with the file name of the one whose details the player opened.
    Maps (Maybe Text)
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
  | -- | None: the map of a link or a procedural one is ready, and a click starts it. Browsers only lock the pointer after one.
    Invited
  deriving stock (Eq)

-- | The course being played, numbered per load (levels can't be compared).
data Course = Course
  { number :: Int
  , level :: Level
  , routes :: [Route]
  -- ^ On a procedural map the ways that its sections are made around.
  , origin :: Origin
  , tries :: [Int]
  -- ^ Those that worked for its sections, on a procedural map.
  }

instance Eq Course where
  a == b = a.number == b.number

-- | The ways through a section.
data Guide = Guide
  { place :: (Int, Int)
  -- ^ The number of the course and that of the checkpoint.
  , ways :: [[Route]]
  -- ^ What is known now, and after each step of work.
  , choice :: Int
  -- ^ Which one the player looks at.
  }

-- | A room to play in with others.
data Room = Room
  { link :: Text
  -- ^ Whoever has it can join.
  , copied :: Bool
  , others :: Map Text Ghost
  -- ^ By their ids.
  }

-- | A map to choose.
data GameMap = GameMap
  { file :: Text
  , about :: Level
  -- ^ With only its name, description and difficulty.
  , mapLevel :: ~Level
  -- ^ Takes long to read, so only when it is needed.
  , runs :: [Run]
  -- ^ The completed ones, newest first.
  , best :: ~(Maybe Log)
  -- ^ The best of those whose inputs are known. Lazy, as only a map that is played needs it.
  }

-- | Whether the menu shows them the same (levels can't be compared).
instance Eq GameMap where
  (==) = (==) `on` \g -> ((g.file, g.runs), (g.about.levelName, g.about.description, g.about.difficulty))

-- | The tutorial first, then the easiest.
mapsInOrder :: [GameMap] -> [GameMap]
mapsInOrder = sortOn (\g -> (g.about.levelName /= "Tutorial", g.about.difficulty, g.about.levelName))

initialModel :: Bool -> Options -> StdGen -> Int -> Model
initialModel phone options seed bestScore =
  stocked
    Model
      { playing = False
      , me = bodyOf (newPlayer emptyLevel)
      , run = Attempt{mine = Log (Start 0 (FromFile "") 0 0 mempty) mempty, rival = Nothing, try = noTry, wrong = Nothing}
      , simTick = 0
      , simClock = 0
      , pending = []
      , lastFrame = Nothing
      , camera = (0, 0)
      , fps = noFps
      , frames = noFrames
      , menuPages = 0
      , previewClock = 0
      , options
      , phone
      , page = Maps Nothing
      , maps = Map.empty
      , mapName = mempty
      , walked = 0
      , course = Course 0 emptyLevel [] (FromFile "") []
      , seed
      , making = Nothing
      , next = []
      , loaded = 0
      , guide = Nothing
      , room = Nothing
      , lastScore = Nothing
      , bestScore
      , problem = Nothing
      , canSave = True
      , sounds = []
      , planned = []
      }

-- | The run that was just finished, with the date. It is the best to race unless the ghost was as fast. A ghost
-- that never finishes, as the map or the rules have changed since, loses too.
addRun :: Text -> Model -> Model
addRun date m = m{maps = Map.adjust (\g -> g{runs = Run{seconds = runSeconds m.me.now, date} : g.runs, best = if beaten then Just m.run.mine else g.best}) m.mapName m.maps}
  where
    beaten = null [() | Just ghost <- [m.run.rival], let there = ghost.body.now, isJust there.finishedAt, runSeconds there <= runSeconds m.me.now]

addMap :: GameMap -> Model -> Model
addMap g m = m{maps = Map.insert g.file g m.maps}

-- | Starts another run. In infinite mode the last one gets its score, and the new one is on a new course. Players
-- who are faster than the game can make that start on the same one again.
restart :: Model -> Model
restart m
  | isEndless m = (if startMade m then startInfinite else startOver) m{lastScore = Just m.me.now.checkpoint}
  | otherwise = startOver m

-- | Back to the start of the course. The clock, the look and what the player holds go on, but
-- a GA key still held doesn't start one there.
startOver :: Model -> Model
startOver m = m{me = bodyOf (standing m.course.level mine.start), run = Attempt{mine, rival, try = noTry, wrong = Nothing}}
  where
    mine = newLog m m.me.now
    rival = (\best -> ghostOf "Best run" (standing m.course.level best.start) best) <$> ((.best) =<< Map.lookup m.mapName m.maps)

-- | A run that starts now, from what the player does. A GA key that is still held doesn't start one there.
newLog :: Model -> PlayerState -> Log
newLog m p = Log Start{number = m.run.mine.start.number + 1, origin = m.course.origin, yaw = p.yaw, pitch = p.pitch, held = Set.delete GA p.held} mempty

-- | Changes the room, if there is one. At once, as it changes in every frame: a change left for later
-- would keep the frame before it in memory.
inRoom :: (Room -> Room) -> Model -> Model
inRoom f m = m{room = f <$!> m.room}

-- | Whether a ghost is on the course that is played here.
isHere :: Model -> Ghost -> Bool
isHere m g = picked m && g.heard.start.origin == m.course.origin

moveGhosts :: Double -> Model -> Model
moveGhosts elapsed m = inRoom (\r -> r{others = Map.Strict.map move r.others}) m{run = m.run{rival = race time m.course.level <$!> m.run.rival}}
  where
    -- That of the run's timer, between the last two ticks.
    time = fromIntegral m.me.now.ticks - (if m.me.before.ticks < m.me.now.ticks then 1 - sinceTick m else 0)
    move g
      | not (isHere m g) = follow elapsed Nothing g
      -- One that is ahead in infinite mode waits until its part of the course is made.
      | isEndless m, g.body.now.checkpoint + 4 >= length m.course.level.checkpoints = g
      | otherwise = follow elapsed (Just m.course.level) g

-- | Starts the course that someone else is on, from the tries that worked for them.
goTo :: Origin -> [Int] -> Model -> Model
goTo origin tries = case origin of
  FromFile file -> playMap file
  Made recipe -> make recipe tries

-- | Starts a map, by its file name, from its first checkpoint.
playMap :: Text -> Model -> Model
playMap file m = maybe m (\g -> startOver (setLevel g.mapLevel m{mapName = file, problem = Nothing})) (Map.lookup file m.maps)

-- | Starts making a procedural map, from the tries that are known to work. Once all of it is there, a click starts it.
make :: Recipe -> [Int] -> Model -> Model
make recipe tries m = m{making = listToMaybe (buildMap recipe tries), loaded = 0}

-- | Starts on what is made of a procedural map.
begin :: Making -> Model -> Model
begin now m = startOver (grown now (setCourse (Made now.plan) emptyLevel [] m{making = Nothing, mapName = mempty, problem = Nothing}))

-- | Another procedural map with the same options.
newNumber :: Model -> Model
newNumber m = m{seed = later, options = m.options{recipe = m.options.recipe{mapNumber}}}
  where
    (mapNumber, later) = randomR (1, 999999) m.seed

-- | Starts the next course of infinite mode, or waits until enough of it is there.
startInfinite :: Model -> Model
startInfinite m = case m.next of
  now : later -> (if playable now then begin now else \m' -> m'{making = Just now, loaded = 0}) (stocked m{next = later})
  [] -> m

-- | Whether the next course of infinite mode can start.
startMade :: Model -> Bool
startMade m = any playable (take 1 m.next)

-- | With enough next courses of infinite mode for a few quick resets in a row.
stocked :: Model -> Model
stocked m
  | length m.next >= 5 = m
  | otherwise = stocked m{next = m.next <> take 1 (buildMap (endlessRecipe number) []), seed = later}
  where
    (number, later) = randomR (1, 999999999) m.seed

-- | Whether the player has picked a map or the infinite mode.
picked :: Model -> Bool
picked m = m.course.number > 0

setLevel :: Level -> Model -> Model
setLevel level m = setCourse (FromFile m.mapName) level [] m

setCourse :: Origin -> Level -> [Route] -> Model -> Model
setCourse origin level routes m = m{course = Course (m.course.number + 1) level routes origin []}

-- | Tells the player that a map didn't load, and why.
mapProblem :: Text -> Text -> Model -> Model
mapProblem file why m = m{problem = Just ("The map didn't load: " <> file <> ": " <> why)}

-- | Swaps in a new version of a map. If it is being played, the place in the run stays unless its checkpoint is gone.
-- If it doesn't load, the course stays.
changeMap :: Text -> Text -> Model -> Model
changeMap file src m = case parseMap src of
  Left err -> mapProblem file err m
  Right level
    | file /= m.mapName -> loaded
    | m.me.now.checkpoint < length level.checkpoints -> setLevel level loaded
    | otherwise -> restart (setLevel level loaded)
    where
      loaded = m{maps = Map.adjust (\g -> g{about = level, mapLevel = level}) file m.maps, problem = Nothing}

-- | The most ticks run in one frame; after a longer stall the run time skips ahead.
maxTicksPerFrame :: Int
maxTicksPerFrame = 24

-- | Changes the game at a time, with the input until then. The next frame is only for the
-- page: a new course or colorscheme takes long to draw.
respond :: Double -> [Raw] -> (Model -> Model) -> Model -> Model
respond t raws f m0 = m{planned = if null m.planned then [id] else m.planned}
  where
    m = takeInput t raws (f m0)

-- | The game at a frame's time, from the input since the last frame, the look now, and what is made of the maps.
nextFrame :: Double -> [Raw] -> (Double, Double) -> [Making] -> Model -> Model
nextFrame t raws camera made m0 = case m0.planned of
  f : later -> takeInput t raws (f m0{planned = later})
  [] | isJust m0.making -> worked t (withMade (takeInput t raws m0))
  [] ->
    seekWays . moveGhosts frameMs . runTicks maxTicksPerFrame $
      m1{lastFrame = Just t, menuPages, previewClock, camera, fps = countFrame t m0.fps, frames = if m0.options.showFrames then recordFrame t m0.frames else noFrames}
  where
    menuPages = if m0.menuPages == 0 then 0 else min 5 (m0.menuPages + 1)
    withMade m = flipfoldl' grown m made
    previewClock = if showsPreviews m0 then m0.previewClock + min 100 frameMs else m0.previewClock
    frameMs = maybe 0 (t -) m0.lastFrame
    m1 = withMade $ takeInput t raws m0{simClock = if m0.playing then m0.simClock + min 100 frameMs else m0.simClock}

-- | Whether the menu is open, with all levels read.
menuOpen :: Model -> Bool
menuOpen m = not m.playing && m.menuPages > 0 && m.page `notElem` [Starting, Invited]

-- | Whether the maps' previews show.
showsPreviews :: Model -> Bool
showsPreviews m = menuOpen m && isMaps m.page
  where
    isMaps = \case
      Maps _ -> True
      _other -> False

-- | In the frame of this time, while the player waits for a procedural map. Once it can be played, a click starts it.
worked :: Double -> Model -> Model
worked t m = case m.making of
  Just now | playable now -> (begin now m){page = Invited, lastScore = Nothing, lastFrame = Just t}
  _more -> m{lastFrame = Just t, loaded = lerp m.loaded (maybe 0 portionOf m.making) 0.1}

-- | The game with what is made of a map by now, wherever it uses that map.
grown :: Making -> Model -> Model
grown now m = m{course, making = newer <$> m.making, next = map newer m.next}
  where
    newer old = if old.plan == now.plan then now else old
    course
      | m.course.origin == Made now.plan
      , length now.made > length m.course.routes || null m.course.routes =
          m.course{level = now.soFar.level, routes = map (.route) (reverse now.made), tries = now.tries}
      | otherwise = m.course

-- | The maps to make in the background, the most urgent first, and for how many ms to work on them at a time. While
-- the player doesn't wait for one, that is a bit less than half of each frame. In the menu, infinite courses are only made
-- on the page that starts them. The others stay in the list, as what is made of them is forgotten without a job.
jobs :: Model -> (Double, [Job])
jobs m = (if isJust m.making then 20 else max 3 (min 7 (430 / m.fps.average)), awaited <> if length m.course.routes < furthest + 8 then course <> next else next <> course)
  where
    awaited = [Job now.plan now.tries playable | Just now <- [m.making]]
    course = [Job recipe m.course.tries (\now -> resting || length now.made >= furthest + lead) | Made recipe <- [m.course.origin], endless recipe]
    next = [Job now.plan now.tries (\made -> resting && m.page /= Procedural || playable made) | now <- m.next]
    resting = not (m.playing && isEndless m)
    -- The checkpoint of the player who is the furthest.
    !furthest = foldl' max m.me.now.checkpoint [g.body.now.checkpoint | Just r <- [m.room], g <- Map.elems r.others, isHere m g]

-- | A map to make, from the tries that are known to work, until this holds for what there is of it.
data Job = Job {plan :: Recipe, tries :: [Int], done :: Making -> Bool}

-- | A frame's work on the ways to the next checkpoint.
seekWays :: Model -> Model
seekWays m
  | not (m.options.showWays && m.playing) || isJust m.me.now.finishedAt = m{guide = Nothing}
  | otherwise = case m.guide of
      Just g | g.place == place -> m{guide = Just g{ways = onward 6 g.ways}}
      -- A section of a procedural map is made around a way through it.
      _elsewhere -> m{guide = Just Guide{place, ways = maybe (waysThrough level m.me.now.checkpoint) (\r -> [[r]]) (m.course.routes !? m.me.now.checkpoint), choice = 0}}
  where
    level = m.course.level
    place = (m.course.number, m.me.now.checkpoint)
    onward n = \case
      _ : later@(_ : _) | n > (0 :: Int) -> onward (n - 1) later
      ways -> ways

-- | The way that the player looks at, by its place in the list.
pickedWay :: Guide -> Maybe (Int, Route)
pickedWay g = traverseToSnd (known !?) =<< if null known then Nothing else Just (g.choice `mod` length known)
  where
    known = concat (take 1 g.ways)

-- | What the input until a time does, before the ticks that it is for.
takeInput :: Double -> [Raw] -> Model -> Model
takeInput t raws m = foldl' (takeRaw t) m raws

takeRaw :: Double -> Model -> Raw -> Model
takeRaw t m r = case r.rawKind of
  LockChanged True -> m{playing = True, page = Maps Nothing}
  LockChanged False ->
    m{playing = False, pending = m.pending ++ map (now . Release) every, page = if m.page == Starting then Maps Nothing else m.page}
  _ | isJust m.making -> m
  Looked -> pend [now Look]
  Commanded c pressed -> case c of
    -- See 'toggled'.
    Act GA | m.options.toggleGa -> pend [now (Press GA) | pressed]
    -- A jump that is held from now on isn't ended by a tap from just before.
    Act Jump | pressed, m' <- pend [now (Press Jump)] -> m'{pending = filter (\e -> e.evKind /= Release Jump || e.evTime <= (now Look).evTime) m'.pending}
    Act a -> pend [now ((if pressed then Press else Release) a)]
    _ | not pressed -> m
    TapJump -> pend [now (Press Jump), later tickMs (Release Jump)]
    BackToCheckpoint -> pend [now Respawn]
    RestartRun -> restart m
    SkipBack -> skip (-1)
    SkipForward -> skip 1
    ShowWays -> forget m{options = m.options{showWays = not m.options.showWays}}
    NextWay -> forget m{guide = (\g -> g{choice = g.choice + 1}) <$> m.guide}
  Captured chord -> case m.page of
    Rebinding c -> m{page = Controls, options = m.options{bindings = bind c chord m.options.bindings}}
    _other -> m{page = Controls}
  where
    forget m' = m'{run = m'.run{wrong = Nothing}}
    pend events = if m.playing then m{pending = m.pending ++ events} else m
    skip n = if isEndless m then m else pend [now (Skip n)]
    now = later 0
    later delay = Event (runTime + delay) r.rawYaw r.rawPitch
    -- The input's time on the run clock; never in a tick that already ran.
    runTime = min m.simClock (max (fromIntegral m.simTick * tickMs) (m.simClock - (t - r.rawTime)))

-- | How far the time is from the last tick to the next one.
sinceTick :: Model -> Double
sinceTick m = m.simClock / tickMs - fromIntegral m.simTick

-- | The ticks up to the clock, but no more than so many.
runTicks :: Int -> Model -> Model
runTicks n m
  | tickEnd m > m.simClock = m
  | n == 0 = m{simClock = fromIntegral m.simTick * tickMs}
  | otherwise = runTicks (n - 1) (runTick m)

tickEnd :: Model -> Double
tickEnd m = fromIntegral (m.simTick + 1) * tickMs

runTick :: Model -> Model
runTick m =
  judge m now . afterTick m now $
    m
      { me
      , run = m.run{mine}
      , simTick = m.simTick + 1
      , -- A toggled GA is let go when it ends, so that the next press starts another.
        pending = [Event (tickEnd m) next.yaw next.pitch LetGoGa | m.options.toggleGa, isJust m.me.now.ga, isNothing next.ga] <> later
      , walked
      , sounds = m.sounds <> soundsOf m.me.now next <> steps
      }
  where
    (now, later) = first (if m.options.toggleGa then toggled (Set.member GA m.me.now.held) else id) (partition ((< tickEnd m) . (.evTime)) m.pending)
    me = moveOn m.course.level now m.me
    next = me.now
    (walked, steps) = walk m.walked next
    -- It starts again when the timer does. A death does that after the tick, a reset or a skip back to the start before it.
    mine
      | isJust next.skippedFrom = record now m.run.mine
      | next.ticks == 0 = newLog m next
      | m.me.now.ticks == 0 || next.ticks /= 1 = record now m.run.mine
      | otherwise = record [case e.evKind of { Skip _ -> e{evKind = Respawn}; _other -> e } | e <- now] (newLog m m.me.now)

-- | With a toggled GA, a press lets go of it if it is on. That is only known in the press's own tick: GA can end just before.
toggled :: Bool -> [Event] -> [Event]
toggled isOn = \case
  [] -> []
  e : later -> case e.evKind of
    Press GA | isOn -> e{evKind = LetGoGa} : toggled False later
    Press GA -> e : toggled True later
    kind -> e : toggled (isOn && kind `notElem` [LetGoGa, Release GA, Respawn]) later

-- | Follows the player's try, and once it fails, says what was the most off about it. Takes the game before
-- the tick, the tick's events, and the game after it.
judge :: Model -> [Event] -> Model -> Model
judge before now m
  | failed before now m = ended ((told =<< pickedWay =<< before.guide) <|> before.run.wrong)
  | m.me.now.checkpoint /= before.me.now.checkpoint = ended Nothing
  | otherwise = m{run = m.run{try}}
  where
    ended wrong = m{run = m.run{try = noTry, wrong}}
    try = watch before.simTick now before.me.now m.me.now before.run.try
    told (_, r) = mistake before.course.level before.me.now.checkpoint r.way before.simTick try

-- | Whether a tick put the player back at a checkpoint.
failed :: Model -> [Event] -> Model -> Bool
failed before now m = m.me.now.deaths > before.me.now.deaths || any ((== Respawn) . (.evKind)) now

-- | In infinite mode a reset ends the run. Takes the game before the tick, the tick's events, and the game after it.
afterTick :: Model -> [Event] -> Model -> Model
afterTick before now m
  | not (isEndless m) = m
  | failed before now m = restart m
  | otherwise = m{bestScore = max m.bestScore m.me.now.checkpoint}

-- | Whether infinite mode is played.
isEndless :: Model -> Bool
isEndless m = case m.course.origin of
  Made recipe -> endless recipe
  FromFile _ -> False

-- | A sound effect.
data Sound
  = -- | A step as if on clouds, with its volume.
    Footstep Double
  | -- | A slingshot or superjump, with its charge.
    Launch Double
  | -- | A landing jump.
    Bhop
  | -- | Picking up an orb.
    OrbPickup
  | CheckpointReached
  | -- | Reaching the last checkpoint.
    CourseFinished
  | Death

soundsOf :: PlayerState -> PlayerState -> [Sound]
soundsOf before after
  | after.deaths > before.deaths = [Death]
  | otherwise =
      [Launch charge | after.boost > before.boost, Just charge <- [(chargeOf . (.gaTime) <$> before.ga) <|> (fst <$> before.cancelled)]]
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
    (stride, volume) = if p.crouched then (1.5, 0.007) else (2, 0.014)

-- | Whether holding jump changes the fall, which it does from the peak of a flight on.
gliding :: PlayerState -> Bool
gliding p = Set.member Jump p.held && not p.grounded && isNothing p.ga && p.vel.y < 0
