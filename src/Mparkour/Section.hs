-- | The sections of procedural maps, of several kinds. Each is made around a way that is played in the
-- sim: the way comes first, then the checkpoint where it ends, and then what is in the way of others.
module Mparkour.Section (Kind (..), kindsAt, Stage (..), Site (..), startOf, Theme, themeOf, Built (..), sectionsAt) where

import Control.Monad (guard, mfilter, replicateM, when)
import Control.Monad.State.Strict (evalStateT, lift, state)
import Data.List (find, (!?))
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Infinite (column, cuboid)
import Mparkour.Level
import Mparkour.Math hiding (look)
import Mparkour.Reach (Obstacle (..), obstacle)
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Sim
import Mparkour.Steer qualified as Steer
import Mparkour.Ways
import System.Random (StdGen, splitGen)

-- | What makes a section hard.
data Kind
  = -- | Obstacles around a flight under the open sky.
    Open
  | -- | A top as high as a launch gets.
    Tower
  | -- | A checkpoint as far as a slingshot gets under a low roof.
    Roof
  | -- | A wall that hangs down, and right behind it a red block as high as a slingshot from under the wall gets.
    Fence
  | -- | The same with a platform instead of the block.
    Ledge
  deriving stock (Show, Eq)

-- | A section with its solids, and the way through it that it is made around.
data Stage = Stage
  { kind :: Kind
  , from :: Checkpoint
  , crystal :: Vec
  , to :: Checkpoint
  , platform :: [Obstacle]
  -- ^ What its checkpoint stands on, if that isn't the ground.
  , blocks :: [Obstacle]
  -- ^ What is in the way.
  , red :: [Poly]
  -- ^ What kills.
  , route :: Route
  , flights :: [[Vec]]
  -- ^ Where the player is when they are off by as much as they may be.
  }

-- | Where the next section goes.
data Site = Site
  { curve :: GaCurve
  , recipe :: Recipe
  , h :: Double
  -- ^ How hard it is.
  , beyond :: Int
  -- ^ By how many ticks a launch must be off to fail.
  , before :: [Stage]
  -- ^ The sections before it, the last one first.
  }

startOf :: Site -> Checkpoint
startOf site = maybe (circle (hardnessIn site.recipe site.recipe.easiest) 0) (.to) (listToMaybe site.before)

-- | The kinds that work there. From high up the player glides too far for some of them, and in the open there
-- is always an easier way when a section should be hard.
kindsAt :: Site -> [Kind] -> [Kind]
kindsAt site = filter $ \case
  Open -> site.h < 0.7 || not (climbs site.recipe)
  Tower -> hard && (high < 6 || not slings)
  Roof -> hard && slings && high < 7
  Ledge -> hard && slings && high < 8
  Fence -> hard && slings
  where
    hard = climbs site.recipe && site.h > 0.15
    high = (startOf site).cpCentre.y
    slings = has site Slingshot

has :: Site -> Tech -> Bool
has site tech = Set.member tech site.recipe.allowed

-- | What several tries for a section have in common. Some looks and techs fit in less often than others, so
-- they need more tries.
data Theme = Theme {look :: Look, opener :: Start, launch :: Move, launches :: [Move], bhops :: Bool}

themeOf :: Site -> Kind -> Draw Theme
themeOf site kind = do
  look <- oneOf Walls [Towers, Wings, Blocks, Beams]
  -- Sections in a row mostly start differently.
  repeated <- (< 0.3) <$> within 0 1
  opener <- case filter (\o -> repeated || o `notElem` map (.route.way.start) (take 1 site.before)) openers of
    [] -> pure plain
    first : more -> oneOf first more
  (launch, launches) <- case techs of
    [] -> pure (Sling 0, [])
    first : more -> oneOf first more
  bhops <- (< 0.3) <$> within 0 1
  pure Theme{look, opener, launch, launches, bhops = bhops && has site BunnyHop}
  where
    openers = plain : [crouchGa | has site CrouchGa] <> [reverseCrouchGa | has site ReverseCrouchGa]
    slings = \case
      [] -> []
      first : more -> [(sling first, map sling more)]
    superjumps = [(superjump 0.5, map superjump [0.03, 0.9]) | has site SuperJump]
    cancels = [(Cancel, []) | has site CancelGa]
    techs = case kind of
      Open -> concat [slings [0, 10, 20, 30, -10, 45] | has site Slingshot] <> superjumps <> concat [slings [-50, -40, -45, -60, -70] | has site SlingDown] <> cancels
      Tower -> concat [slings [70, 60, 45] | has site Slingshot] <> superjumps <> cancels
      Roof -> slings [-10, -20, -30]
      _behindWall -> slings [-15, 5, 25, 45]
    sling = Sling . (* (pi / 180))
    superjump = Superjump . ticksIn

steep :: Move -> Bool
steep = \case
  Sling pitch -> pitch < -0.6
  _other -> False

-- | A GA to a crystal.
data Pull = Pull
  { yaw :: Double
  -- ^ Where the section goes. The crystal is off to one side.
  , target :: Vec
  , begun :: Start
  , around :: [Obstacle]
  -- ^ What was there before and could be in the way, and the ground.
  , states :: [PlayerState]
  -- ^ The player after each tick of it.
  }

-- | A way that a section can be made around.
data Plan = Plan
  { way :: Way
  , ring :: Vec
  , stand :: [Obstacle]
  , needed :: [Poly]
  , paint :: [Poly]
  , pulls :: [PlayerState]
  , goOn :: Way -> Way
  -- ^ How a way that is a bit off goes on after its launch.
  }

-- | A section, the level with only it, and the solids there.
data Built = Built {stage :: Stage, alone :: Level, near :: [Obstacle]}

-- | Some tries for a section of a kind. They have the same GA if it takes longer than the rest to work out.
sectionsAt :: Site -> Kind -> Theme -> StdGen -> [Maybe Built]
sectionsAt site kind theme gen = case mfilter ends (evalStateT (pullOf site kind theme) place) of
  Nothing -> [Nothing]
  Just pull -> map (evalStateT (finished site kind theme pull =<< plan pull)) (take tries (splits ways))
  where
    (place, ways) = splitGen gen
    -- A GA that ends on the ground leaves no time to see why a late launch failed.
    ends pull = any ((> 0.3) . (.pos.y)) (take 1 (reverse pull.states))
    tries = if kind `elem` [Open, Tower] then 8 else 1 :: Int
    plan pull = case kind of
      Open -> hop site theme pull
      Tower -> tower site theme pull
      Roof -> roof site theme pull
      Fence -> behindWall site theme pull False
      Ledge -> behindWall site theme pull True

-- * The sim

levelWith :: Site -> Vec -> [Poly] -> [Obstacle] -> Maybe Checkpoint -> Level
levelWith site crystal red solids to =
  emptyLevel
    { solids = kept (map (.poly) solids)
    , killZones = kept (red <> concatMap (.red) site.before)
    , crystals = [Crystal crystal (Turn 0 0)]
    , checkpoints = startOf site : maybeToList to
    , gaCurve = site.curve
    }
  where
    kept = map (Solid Ground)

-- | A GA past some more solids and red.
pulledPast :: Site -> Pull -> [Poly] -> [Obstacle] -> [PlayerState]
pulledPast site pull red solids = gaFrom level (standingAt level 0) pull.target pull.begun
  where
    level = levelWith site pull.target red (solids <> pull.around) Nothing

played :: Level -> [PlayerState] -> Way -> Maybe [PlayerState]
played level pulled way = arrives . flownOn level way =<< pulled !? (way.after - 1)

-- | A way that is a bit off, as far as it must still work.
offsOf :: Site -> Way -> [Way]
offsOf site way = way : [later t way | slack > 0, t <- [-slack, slack]] <> [way{heading = way.heading + a} | a <- [-aim, aim]] <> [tilted a way | a <- [-aim, aim]]
  where
    slack = slackOf site
    aim = aimOf site

-- | How far off the aim may be. A way that works with twice as much room to aim is too easy.
aimOf :: Site -> Double
aimOf site = aimAt site.h / 3

slackOf :: Site -> Int
slackOf site = min (site.beyond - 1) (slackAt site.h)

later :: Int -> Way -> Way
later ticks way = way{after = way.after + ticks}

tilted :: Double -> Way -> Way
tilted by way = case way.move of
  Sling pitch -> way{move = Sling (pitch + by)}
  _other -> way

-- | The longest way, which keeps a map snappy.
longest :: Int
longest = ticksIn 2.7

-- | The way that gets the most of something, found by climbing from the best of some, and how much of it those
-- get at least that are a bit off. Those that are further off must get less.
most :: Site -> (Way -> Double) -> [Way] -> Draw (Way, Double)
most site score starts = do
  (way, least) <- lift start
  guard (all (\off -> score (later off way) < least - 0.02) [site.beyond, -site.beyond])
  pure (way, least)
  where
    start = do
      first <- listToMaybe [(w, s) | w <- starts, let s = sure 0 w, s > 0]
      pure (foldl' (\known by -> foldl' better known (by (fst known))) (foldl' better first (drop 1 starts)) changes)
    better known w = let s = sure (snd known) w in if s > snd known then (w, s) else known
    -- Also when it is a bit off, unless it isn't above that anyway.
    sure known w = foldl' (\s v -> if s > known then min s (score v) else s) (1 / 0) (offsOf site w)
    changes = [tilt 15, shift, tilt 8, tilt 4, tilt 2, shift, tilt 1]
    tilt by w = [tilted (a * pi / 180) w | a <- [-by, by]]
    shift w = [later (-1) w, later 1 w]

-- * The kinds

pullOf :: Site -> Kind -> Theme -> Draw Pull
pullOf site kind theme = do
  yaw <- (* (site.recipe.turns * harder 0.4 1.1 1.3 site.h)) <$> within (-1) 1
  side <- oneOf 1 [-1]
  angle <- (\a -> yaw + side * a) <$> within 0 (if kind == Open then harder 0.3 1.1 1.4 site.h else 0.6)
  high <-
    if
      | kind == Roof -> subtract from.y <$> within 1 5
      | kind `elem` [Fence, Ledge] -> within 2 6
      | steep theme.launch -> within 4 12
      | theme.opener == crouchGa -> within 1.2 3
      | otherwise -> within 2 7
  let around = ground : [o | s <- site.before, o <- s.platform <> s.blocks, close o.poly]
      close poly = and [any ((> axis poly.polyMin - 8) . axis) places && any ((< axis poly.polyMax + 8) . axis) places | axis <- [(.x), (.z)]]
      places = [from, from + 40 *^ dirOf yaw 0]
      to distance = pull{states = pulledPast site pull [] []}
        where
          pull = Pull{yaw, target = from + distance *^ dirOf angle 0 + withY high 0, begun = theme.opener, around, states = []}
  case kind of
    Open -> to <$> within 11 (harder 17 22 26 site.h)
    Tower -> do
      -- GA is over as soon as launches have their full speed, so that each tick before is worse.
      extra <- within 0 (harder 4 3 1 site.h)
      short <- within 0 (0.4 * fromIntegral charged)
      let lasts distance = length (to distance).states > charged - 1 + floor extra - floor short
          halved (near, far) = let middle = (near + far) / 2 in if lasts middle then (near, middle) else (middle, far)
      pure (to (fst (foldl' (\known _ -> halved known) (gaMinRange, 15) [1 .. 7 :: Int])))
    _farthest -> to <$> within 5 13
  where
    from = (startOf site).cpCentre
    ground = maybe (error "no ground") obstacle (cuboid 0 (withY (-1) from) (V3 200 1 200))

-- | A flight that ends on the ground or on a platform, maybe after a bhop off the ground or off a pillar.
hop :: Site -> Theme -> Pull -> Draw Plan
hop site theme pull = do
  move <- oneOf theme.launch theme.launches
  after <- (\r -> soonest + 3 * floor (r * fromIntegral steps)) <$> within 0 1
  q <- lift (pull.states !? (after - 1))
  let way = Way{start = pull.begun, after, heading = pull.yaw, move, bhop = Nothing, end = if steep move then 1 else maxBound}
      glide = flownOn empty way q
      top = highestOf glide
      -- An end of a glide after some time. Long glides are no fun.
      endOf states first r = if steep move && first == 0 then 1 else first + peakAt (drop first states) + 1 + ticksIn (r * harder 1 0.5 0.2 h)
  ends <- endOf glide 0 . (^ (2 :: Int)) <$> within 0 1
  pad <- (\r -> if r < 0.5 && top < 6 then 0 else lerp (max 1 (top - 5)) (max 1 (top - 1)) r) <$> within 0 1
  let hopped = flownOn empty way{end = ends} q
  bhop <- if theme.bhops then lift ((\(landing, _) -> Just (ends, landing - 2)) <$> landsOn pad ends hopped) else pure Nothing
  let needed = [poly | pad > 0, Just (_, press) <- [bhop], p <- take 1 (drop (press + 2) hopped), Just poly <- [column 8 pull.yaw (harder 3 1.6 1.3 h) 0 (withY pad p.pos) pad]]
      room = levelWith site pull.target [] (map obstacle needed <> pull.around) Nothing
      bounced = if theme.bhops then flownOn room way{bhop} q else glide
      again = maybe 0 ((+ 3) . snd) bhop
      peak = highestOf (drop again bounced)
  guard (not theme.bhops || any (uncurry bhopped) (take 9 (drop (again - 6) (zip bounced (drop 1 bounced)))))
  onGround <- (< 0.2) <$> within 0 1
  high <- if onGround || site.recipe.heights <= 0 then pure 0 else floorAt <$> within (max 1 (harder 1 1 (peak - 2) h)) (peak - harder 1 0.5 0.1 h)
  guard (high <= site.recipe.heights * harder 7 14 30 h)
  end <- endOf bounced again <$> within 0 1
  (_, spot) <- lift (landsOn high (max again end) (flownOn room way{bhop, end} q))
  guard (norm (horizontal (spot - (startOf site).cpCentre)) > if steep move then 11 else 14)
  let ring = withY high spot
  stand <- standFor site pull 0.6 ring
  pure Plan{way = way{bhop, end}, ring, stand, needed, paint = [], pulls = pull.states, goOn = id}
  where
    h = site.h
    empty = levelWith site pull.target [] pull.around Nothing
    -- The first launch that is tried, and how many more until GA arrives.
    soonest = ticksIn 0.24
    steps = (length (takeWhile (any ((<= 0) . (.gaCoast)) . (.ga)) pull.states) - soonest) `div` 3

tower :: Site -> Theme -> Pull -> Draw Plan
tower site theme pull = do
  move <- oneOf theme.launch theme.launches
  after <- (\r -> length pull.states - slack - floor (r * fromIntegral (site.beyond - slack))) <$> within 0 1
  q <- lift (pull.states !? (after - 1))
  early <- lift (pull.states !? max 0 (after - site.beyond - 1))
  -- Those who launch earlier stay below it.
  let lowest = Steer.lift + reached move early
      highest = Steer.lift + reached move q - 0.06
      way = Way{start = pull.begun, after, heading = pull.yaw, move, bhop = Nothing, end = maxBound}
      (rise, fall) = splitAt (peakAt glide) glide
      glide = flownOn (levelWith site pull.target [] pull.around Nothing) way q
  guard (lowest < highest)
  high <- within lowest highest
  -- The top's edge can still catch the player there.
  let near = takeWhile ((> high - Steer.lift + 0.05) . (.pos.y)) fall
  late <- floor <$> within 0 (fromIntegral (length near))
  p <- lift (near !? late)
  let ring = withY high (p.pos + ((circle site.h 0).cpRadius - 0.3) *^ dirOf pull.yaw 0)
  stand <- standFor site pull 0.2 ring
  pure Plan{way = way{end = length rise + late}, ring, stand, needed = [], paint = [], pulls = pull.states, goOn = id}
  where
    slack = slackOf site

-- | The farthest that a slingshot gets under a low roof, with a bhop or over a red floor.
roof :: Site -> Theme -> Pull -> Draw Plan
roof site theme pull = do
  start <- if pull.target.y > standHeight then (+ away) <$> within 0.5 2.5 else within (0.6 * away) (1.1 * away)
  gap <- (\r -> lerp 0.8 6 (r * r)) <$> within 0 1
  red <- if has site BunnyHop then (< 0.5) <$> within 0 1 else pure True
  let above = standHeight + gap
      paintTo end = if red then catMaybes [slabAt site pull (-0.5) 0.05 ((startOf site).cpRadius + 0.3) (end - 0.25)] else []
  whole <- lift (slabAt site pull above (above + 25) start (start + 40))
  let pulls = pulledPast site pull (paintTo 50) [obstacle whole]
      room = levelWith site pull.target (paintTo 50) (obstacle whole : pull.around) Nothing
      -- A launch with its bhop, and where it lands.
      lands w = do
        q <- pulls !? (w.after - 1)
        let glide = flownOn room w q
        (end, spot) <- landsOn 0 (peakAt glide) glide
        let again = w{bhop = Just (max 1 (end - 2), max 1 (end - 2))}
            flight = flownOn room again q
        (w', (end', spot')) <-
          if red
            then Just (w, (end, spot))
            else do
              guard (any (uncurry bhopped) (take 12 (drop (end - 4) (zip flight (drop 1 flight)))))
              (again,) <$> landsOn 0 (end + 3 + peakAt (drop (end + 3) flight)) flight
        guard (w.after + end' < longest)
        pure (w'{end = end'}, spot')
      goOn w = maybe w fst (lands w{bhop = Nothing, end = maxBound})
  (best, least) <- most site (maybe (-1) (along site pull . snd) . lands) (startsOf site theme pulls pull)
  (way, spot) <- lift (lands best)
  let r = (circle site.h 0).cpRadius
      ringAt edge = withY 0 (spot + (edge + r - along site pull spot) *^ dirOf pull.yaw 0)
      works edge = all (isJust . played (levelWith site pull.target (paintTo edge) (obstacle whole : pull.around) (Just (circle site.h (ringAt edge)))) pulls . goOn) (offsOf site best)
  edge <- lift (find works (map (least +) [0.4, 0.3 .. -0.4]))
  -- Behind the checkpoint a wall keeps players from flying over the roof.
  let end = edge + 2 * r + 1.5
      needed = catMaybes [slabAt site pull above (above + 1.5) start end, slabAt site pull (above + 1.5) (above + 25) (end - 1) end]
  pure Plan{way, ring = ringAt edge, stand = [], needed, paint = paintTo edge, pulls, goOn}
  where
    away = norm (horizontal (pull.target - (startOf site).cpCentre))

-- | Under a wall that hangs down, and then as high as a slingshot gets from there: over a red block, or onto a
-- platform. Without the wall a steeper launch would get higher.
behindWall :: Site -> Theme -> Pull -> Bool -> Draw Plan
behindWall site theme pull onTop = do
  out <- lift (listToMaybe (reverse pull.states))
  wall <- (+ along site pull out.pos) <$> within 0.4 1.6
  low <- (+ out.pos.y) <$> within 2 3.5
  start <- (+ (wall + 2)) <$> within 1.5 6
  deep <- if onTop then pure 0 else within 1.5 5
  hanging <- lift (slabAt site pull (low + standHeight) (low + 16) wall (wall + 2))
  let solids = obstacle hanging : pull.around
      pulls = pulledPast site pull [] [obstacle hanging]
      room = levelWith site pull.target [] solids Nothing
      -- When a launch is past the start of the block, or past all of it, and how low it is there.
      passes w = do
        q <- pulls !? (w.after - 1)
        let (first, more) = break ((> start - playerRadius) . along site pull . (.pos)) (take longest (flownOn room w q))
            (over, _) = span ((< if onTop then start + 0.3 else start + deep + playerRadius) . along site pull . (.pos)) more
            crossed = length first + length over
        guard (not (null over) && not (null (drop crossed (first <> more))) && w.after + crossed < longest)
        pure (crossed, foldl' min (1 / 0) (map (.pos.y) over))
  (best, least) <- most site (maybe (-1) snd . passes) (startsOf site theme pulls pull)
  -- Else a player who bumps into the wall gets as high.
  guard (least > low + 0.3)
  let tops = map (least +) [0.4, 0.3 .. -0.3]
      works red more ring w = all (isJust . played (levelWith site pull.target red (more <> solids) (Just (circle site.h ring))) pulls) (offsOf site w)
      plan way ring stand needed paint = Plan{way, ring, stand, needed = hanging : needed, paint, pulls, goOn = id}
  if onTop
    then do
      shape <- state splitGen
      let ringAt top = withY top (from + (start + (circle site.h 0).cpRadius) *^ dirOf pull.yaw 0)
          standAt top = fromMaybe [] (evalStateT (standFor site pull 0.2 (ringAt top)) shape)
      top <- lift (find (\y -> works [] (standAt y) (ringAt y) best) tops)
      pure (plan best (ringAt top) (standAt top) [] [])
    else do
      (crossed, _) <- lift (passes best)
      high <- floorAt <$> if from.y > 4 then within (from.y - 10) (from.y - 6) else within (-1) (least - 1)
      q <- lift (pulls !? (best.after - 1))
      let way = best{end = crossed + 3}
      (_, spot) <- lift (landsOn high crossed (flownOn room way q))
      let ring = withY high spot
      stand <- standFor site pull 0.6 ring
      let blockAt top = (,) <$> slabAt site pull 0 (top - 0.05) start (start + deep) <*> slabAt site pull (top - 0.4) top (start - 0.05) (start + deep + 0.05)
      (block, cap) <- lift (find (\(block, cap) -> works [cap] (obstacle block : stand) ring way) (mapMaybe blockAt tops))
      pure (plan way ring stand [block] [cap])
  where
    from = (startOf site).cpCentre

-- | The launches at the end of a GA to start a search for the farthest one from.
startsOf :: Site -> Theme -> [PlayerState] -> Pull -> [Way]
startsOf site theme pulls pull = [Way{start = pull.begun, after = length pulls - slackOf site, heading = pull.yaw, move, bhop = Nothing, end = maxBound} | move <- theme.launch : theme.launches]

-- | How far a place is along a section.
along :: Site -> Pull -> Vec -> Double
along site pull p = dot (p - (startOf site).cpCentre) (dirOf pull.yaw 0)

-- | A slab across a section, from one height to another and from one distance to another.
slabAt :: Site -> Pull -> Double -> Double -> Double -> Double -> Maybe Poly
slabAt site pull bottom top a b = cuboid pull.yaw (withY ((bottom + top) / 2) ((startOf site).cpCentre + ((a + b) / 2) *^ dirOf pull.yaw 0)) (V3 slabWidth ((top - bottom) / 2) ((b - a) / 2))

slabWidth :: Double
slabWidth = 30

floorAt :: Double -> Double
floorAt y = if y < 1 then 0 else y

-- | What a checkpoint stands on, if that isn't the ground: a slab on a pole, or a column.
standFor :: Site -> Pull -> Double -> Vec -> Draw [Obstacle]
standFor site pull wider ring = do
  corners <- oneOf Nothing [Just 4, Just 6, Just 8]
  let r = (circle site.h 0).cpRadius + wider
  pure . map obstacle . catMaybes $
    if
      | ring.y <= 0 -> []
      | Just n <- corners -> [column n pull.yaw r 0 ring ring.y]
      | otherwise -> [column 8 pull.yaw r 0 ring 0.6, column 6 pull.yaw 0.7 0 (ring - V3 0 0.6 0) (ring.y - 0.6)]

-- * The rest of a section

-- | A section around a plan, with obstacles that leave room for it, if other launches don't work there.
finished :: Site -> Kind -> Theme -> Pull -> Plan -> Draw Built
finished site kind theme pull plan = do
  let Plan{way, ring, stand, needed, paint, pulls, goOn} = plan
      to = circle site.h ring
      offs = map goOn (offsOf site way)
      levelOf blocks = levelWith site pull.target paint (stand <> blocks <> pull.around) (Just to)
      must = map obstacle needed
      tight furthest level = not (any (isJust . played level pulls) [w | off <- [site.beyond .. furthest], side <- [-1, 1], let late = later (side * off) way, w <- [late, goOn late]])
  guard (all (\c -> norm (horizontal (c.cpCentre - to.cpCentre)) > c.cpRadius + to.cpRadius + (if ring.y > c.cpCentre.y + 3 then 3 else 8)) circles)
  guard (and [distanceTo poly c.cpCentre > c.cpRadius | (polys, c) <- (concatMap (.red) site.before, to) : map (paint,) circles, poly <- polys])
  flown' <- lift (traverse (played (levelOf must) pulls) offs)
  guard (way.after + sum (map length (take 1 flown')) < longest)
  when (kind /= Open) $ guard (tight (site.beyond + 2) (levelOf must))
  let flights = map (map (.pos)) (pulls : flown')
      -- Where the player is on their way, and not just going up.
      onWay = [p | p <- concat (take 1 flown'), norm (horizontal p.vel) > 3, all (\c -> norm (horizontal (p.pos - c.cpCentre)) > c.cpRadius + 1.5) [from, to]]
      -- They leave room around the checkpoints, and aren't in the way of the GA, the flights or the next crystals.
      harmless new = not (null new) && all (\o -> all (clearOf o) (to : circles) && not (any (\(eyes, there) -> segmentHitsPoly eyes there o.poly) sights)) new && not (any (touches (roomAt site.h) new) flights)
  count <- if kind == Open then (\r -> floor (site.recipe.obstacles * (harder 2 3 4 site.h + r))) <$> within (-0.3) 0.9 else floor . (* site.recipe.obstacles) <$> within 0 3
  gates <- replicateM (4 * count) $ do
    p <- (\r -> drop (floor (r * fromIntegral (length onWay))) onWay) <$> within 0 1
    maybe (pure []) (gate site.h (kind /= Open) theme.look (drop 1 flights)) (listToMaybe p)
  let kept = take count (filter harmless (map (map obstacle) gates))
      blocks = must <> concat kept
      level = levelOf blocks
  guard (kind /= Open || length kept >= min 2 (count `div` 2))
  guard (tight (length pulls) level)
  -- The GA and the sections before are as they were.
  guard (map (.pos) (take way.after (gaFrom level (standingAt level 0) pull.target way.start)) == map (.pos) (take way.after pulls))
  guard (not (any (any (touches 0 (stand <> blocks <> map obstacle paint)) . (.flights)) site.before))
  states <- lift (traverse (played level pulls) offs)
  flight <- lift (listToMaybe states)
  let stage = Stage{kind, from, crystal = pull.target, to, platform = stand, blocks, red = paint, route = routeOf way pulls flight, flights}
  pure Built{stage, alone = level, near = stand <> blocks <> pull.around}
  where
    from = startOf site
    circles = from : map (.from) site.before
    clearOf o c = distanceTo o.poly c.cpCentre > c.cpRadius + 0.5
    standing = standingAt (levelWith site pull.target [] [] Nothing) 0
    -- From where they look at the crystal, crouched or not, and at where the next ones can be.
    sights = [(eyes, pull.target) | eyes <- [eyePos standing, eyePos standing{height = crouchHeight}]] <> [(eyes, eyes + 12 *^ dirOf (site.recipe.turns * a) b) | let eyes = plan.ring + V3 0 crouchHeight 0, a <- [-1, 0, 1], b <- [0.2, 0.7]]

-- * Flights

-- | How high a launch out of a GA gets.
reached :: Move -> PlayerState -> Double
reached move p = p.pos.y + rise * rise / (2 * gravity)
  where
    rise = v.y + gravity * tickDt / 2
    v = launchVelocity (chargeOf (maybe 0 (.gaTime) p.ga)) (case move of Sling pitch -> dirOf 0 pitch; _other -> up)

-- | How high a flight gets that starts upward.
highestOf :: [PlayerState] -> Double
highestOf flight = maybe 0 (.pos.y) (flight !? max 0 (peakAt flight - 1))

peakAt :: [PlayerState] -> Int
peakAt = length . takeWhile ((> 0) . (.vel.y))

-- | When and where a flight comes down through a height, after so many ticks.
landsOn :: Double -> Int -> [PlayerState] -> Maybe (Int, Vec)
landsOn high after flight = case break (\(_, p) -> p.pos.y < high + landingReach) (drop after (zip [0 ..] flight)) of
  (_ : _, (n, p) : _) | p.vel.y <= 0 -> Just (n, p.pos)
  -- The ground ends it.
  (before, []) | high <= 0 -> fmap (.pos) <$> listToMaybe (reverse before)
  _never -> Nothing
