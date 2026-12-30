-- | The kinds of sections. Each finds a way out of a GA, and what makes that way the only one.
module Mparkour.Plan (Plan (..), planOf, levelOf, flightsOf, longest) where

import Control.Monad ((<=<))
import Control.Monad.State.Strict (lift)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Player
import Mparkour.Prelude
import Mparkour.Pull
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Sim
import Mparkour.Steer qualified as Steer
import Mparkour.Track hiding (begun)
import Mparkour.Ways

-- | A way, the checkpoint where it ends, and what the way needs to work, or for others not to.
data Plan = Plan
  { way :: Way
  , ring :: Vec
  -- ^ The middle of the checkpoint.
  , stand :: [Obstacle]
  -- ^ What that is on.
  , needed :: [Obstacle]
  , red :: [Poly]
  -- ^ What kills.
  , pulls :: [PlayerState]
  -- ^ The player after each tick of GA.
  , goOn :: Way -> Way
  -- ^ How a player goes on after a launch that is a bit off.
  }

planOf :: Kind -> Pull -> Draw Plan
planOf = \case
  Open -> hop
  Tower -> tower
  Roof -> roof
  Fence -> fence
  Ledge -> ledge

-- | A plan with nothing around its way.
bare :: Pull -> Way -> Vec -> Plan
bare pull way ring = Plan{way, ring, stand = [], needed = [], red = [], pulls = pull.states, goOn = id}

-- | The section of a plan, with some more obstacles.
levelOf :: Pull -> Plan -> [Obstacle] -> Level
levelOf pull plan more = levelWith pull plan.red (plan.stand <> plan.needed <> more) (Just (circleAt pull.site.h plan.ring))

-- | The flights there of the plan's way and of those that are a bit off, if all of them get to the checkpoint.
flightsOf :: Pull -> Plan -> [Obstacle] -> Maybe [[PlayerState]]
flightsOf pull plan more = traverse (arrives <=< flown (levelOf pull plan more) plan.pulls . plan.goOn) (offsOf pull.site plan.way)

works :: Pull -> Plan -> Bool
works pull plan = isJust (flightsOf pull plan [])

-- | The longest way in ticks, which keeps a map snappy.
longest :: Int
longest = ticksIn 2.7

-- * Under the open sky

-- | A flight that ends on the ground or on a platform, maybe after a bhop. Nothing makes it hard yet.
hop :: Pull -> Draw Plan
hop pull@Pull{site, theme} = do
  move <- oneOf theme.launches
  after <- (soonest +) . floor <$> within 0 (fromIntegral (arrival - soonest))
  let dives = steep move
      way = (wayOut pull after move){end = if dives then 1 else maxBound}
  glide <- lift (flown (levelWith pull [] [] Nothing) pull.states way)
  leg <- if theme.bhops then bounced pull way glide else pure Leg{by = way, pillar = [], states = glide, since = 0}
  -- Then it comes down somewhere below its peak.
  let peak = highestOf (drop leg.since leg.states)
  onGround <- chance 0.2
  high <- if onGround || site.recipe.heights <= 0 then pure 0 else floorAt <$> within (harder 1 1 (peak - 2) h) (peak - harder 1 0.5 0.1 h)
  guard (high <= site.recipe.heights * harder 7 14 30 h)
  end <- if dives && not theme.bhops then pure 1 else glideEnd h leg.states leg.since
  (_, spot) <- lift (landsOn high (max leg.since end) =<< flown (levelWith pull [] leg.pillar Nothing) pull.states leg.by{end})
  guard (norm (horizontal (spot - (startOf site).cpCentre)) > if dives then 11 else 14)
  let ring = withY high spot
  stand <- standFor pull 0.6 ring
  pure (bare pull leg.by{end} ring){stand, needed = leg.pillar}
  where
    h = site.h
    soonest = ticksIn 0.24
    arrival = length (takeWhile (any pulling . (.ga)) pull.states)

-- | A hop that hasn't come down yet: the pillar it needs, its flight, and from which tick on it can end.
data Leg = Leg {by :: Way, pillar :: [Obstacle], states :: [PlayerState], since :: Int}

-- | A bhop out of a glide, off the ground or off a pillar.
bounced :: Pull -> Way -> [PlayerState] -> Draw Leg
bounced pull way glide = do
  end <- if way.end == 1 then pure 1 else glideEnd h glide 0
  onGround <- chance 0.5
  high <- if onGround && top < 6 then pure 0 else within (max 1 (top - 5)) (max 1 (top - 1))
  hopped <- lift (flown (levelWith pull [] [] Nothing) pull.states way{end})
  (landing, spot) <- lift (landsOn high end hopped)
  let pillar = [obstacle poly | high > 0, Just poly <- [column 8 pull.yaw (harder 3 1.6 1.3 h) (withY high spot) high]]
      again = way{bhop = Just (end, landing - 2)}
  states <- lift (flown (levelWith pull [] pillar Nothing) pull.states again)
  guard (bounces landing states)
  pure Leg{by = again, pillar, states, since = landing + 1}
  where
    h = pull.site.h
    top = highestOf glide

-- | When a glide ends that starts at a tick of a flight: some time after its peak. Long glides are no fun.
glideEnd :: Double -> [PlayerState] -> Int -> Draw Int
glideEnd h states since = (\r -> since + peakAt (drop since states) + 1 + ticksIn (r * r)) <$> within 0 (sqrt (harder 1 0.5 0.2 h))

-- | Whether a flight has a bhop at about this tick.
bounces :: Int -> [PlayerState] -> Bool
bounces tick flight = any (uncurry bhopped) (take 12 (drop (tick - 5) (zip flight (drop 1 flight))))

-- * As high as a launch gets

-- | Launches out of the end of a GA get higher the later they are. So the top is where only the last ones get.
tower :: Pull -> Draw Plan
tower pull@Pull{site, theme} = do
  move <- oneOf theme.launches
  let after = length pull.states - slackOf site
      way = wayOut pull after move
      highest tick = (Steer.lift +) . reached move <$> pull.states !? (tick - 1)
  glide <- lift (flown (levelWith pull [] [] Nothing) pull.states way)
  tooLow <- lift (highest (max 1 (after - site.beyond)))
  enough <- subtract 0.06 <$> lift (highest after)
  guard (tooLow < enough)
  high <- within tooLow enough
  -- The top's edge can still catch the player a bit below it.
  let (rise, fall) = splitAt (peakAt glide) glide
  (late, p) <- oneOf (zip [0 ..] (takeWhile ((> high - Steer.lift + 0.05) . (.pos.y)) fall))
  let ring = withY high (p.pos + ((circleAt site.h 0).cpRadius - 0.3) *^ dirOf pull.yaw 0)
  stand <- standFor pull 0.2 ring
  pure (bare pull way{end = length rise + late} ring){stand}

-- * As far as a launch gets under a roof

-- | The farthest that a slingshot gets, with a bhop or over a red floor. A high wall at the end of the roof keeps
-- players from flying over it. From the side:
--
-- >                                         +--+
-- >                                         |  |
-- >                 +-----------------------+--+
-- >      crystal    |           roof           |
-- >                 +--------------------------+
-- >
-- > start ########## red floor ######### ring
roof :: Pull -> Draw Plan
roof pull@Pull{site} = do
  start <- if pull.target.y > standHeight then (+ away) <$> within 0.5 2.5 else within (0.6 * away) (1.1 * away)
  above <- (\r -> standHeight + 0.8 + 5 * r * r) <$> within 0 1
  overRed <- if has site BunnyHop then chance (if leaps pull.theme.opener then 0 else 0.5) else pure True
  let floorTo end = [poly | overRed, Just poly <- [slabAt pull (-0.5) 0.05 ((startOf site).cpRadius + 0.3) (end - 0.25)]]
      whole = maybeToList (obstacle <$> slabAt pull above (above + 25) start (start + 40))
      pulls = pulledPast pull (floorTo 50) whole
      room = levelWith pull (floorTo 50) whole Nothing
      -- A launch, with its bhop, up to where it lands.
      landed way = do
        glide <- flown room pulls way
        (end, spot) <- landsOn 0 (peakAt glide) glide
        if overRed then pure (way{end}, spot) else bouncedOn way{bhop = Just (end - 2, end - 2)} end
      bouncedOn way landing = do
        flight <- flown room pulls way
        guard (bounces landing flight)
        let since = landing + 3
        (end, spot) <- landsOn 0 (since + peakAt (drop since flight)) flight
        pure (way{end}, spot)
      goOn way = maybe way fst (landed way{bhop = Nothing, end = maxBound})
      -- How far a launch gets, if it isn't too long.
      reach way = listToMaybe [along pull spot | Just (far, spot) <- [landed way], way.after + far.end < longest]
  (best, least) <- most pull pulls reach
  (way, spot) <- lift (landed best)
  let radius = (circleAt site.h 0).cpRadius
      planTo edge = Plan{way, ring = withY 0 (spot + (edge + radius - along pull spot) *^ dirOf pull.yaw 0), stand = [], needed, red = floorTo edge, pulls, goOn}
        where
          end = edge + 2 * radius + 1.5
          needed = map obstacle (catMaybes [slabAt pull above (above + 1.5) start end, slabAt pull (above + 1.5) (above + 25) (end - 1) end])
  lift (find (works pull) (map planTo (justAbove least)))
  where
    away = norm (horizontal (pull.target - (startOf site).cpCentre))

-- * As high as a slingshot gets from under a wall

-- | A wall that hangs down, and what comes behind it. Without the wall a steeper launch would get higher. From the
-- side, for a ledge:
--
-- >                 +------+
-- >      crystal    | wall |
-- >                 +------+         ring
-- >                               +--------+
-- >                               | stand  |
-- > start                         |        |
--
-- For a fence there is a block with a red top instead, and the checkpoint is behind that.
data Passage = Passage
  { hanging :: Obstacle
  , under :: [PlayerState]
  -- ^ The GA, with the wall there.
  , low :: Double
  -- ^ How high the feet can be under the wall.
  , start :: Double
  -- ^ How far along the section what they have to get over starts.
  }

passage :: Pull -> Draw Passage
passage pull = do
  out <- lift (listToMaybe (reverse pull.states))
  wall <- (+ along pull out.pos) <$> within 0.4 1.6
  low <- (+ out.pos.y) <$> within 2 3.5
  start <- (+ (wall + 2)) <$> within 1.5 6
  hanging <- lift (obstacle <$> slabAt pull (low + standHeight) (low + 16) wall (wall + 2))
  pure Passage{hanging, under = pulledPast pull [] [hanging], low, start}

-- | The way that is the highest from the start of something up to an end, how high it is there at least, and the
-- tick when it is past that.
highestOver :: Pull -> Passage -> Double -> Draw (Way, Double, Int)
highestOver pull p end = do
  (way, least) <- most pull p.under (fmap snd . over)
  (tick, _) <- lift (over way)
  -- Else a player who bumps into the wall gets as high.
  guard (least > p.low + 0.3)
  pure (way, least, tick)
  where
    over way = do
      flight <- take (longest - way.after) <$> flown (levelWith pull [] [p.hanging] Nothing) p.under way
      let (before, there) = break ((> p.start - playerRadius) . along pull . (.pos)) flight
          (heights, after) = span ((< end) . along pull . (.pos)) there
      guard (not (null heights || null after))
      pure (length before + length heights, foldl' min (1 / 0) (map (.pos.y) heights))

-- | Onto a platform.
ledge :: Pull -> Draw Plan
ledge pull@Pull{site} = do
  p <- passage pull
  (way, least, _) <- highestOver pull p (p.start + 0.3)
  let ringAt high = withY high ((startOf site).cpCentre + (p.start + (circleAt site.h 0).cpRadius) *^ dirOf pull.yaw 0)
  shape <- shapeOf
  let planAt high = (bare pull way ring){stand = shaped pull 0.2 shape ring, needed = [p.hanging], pulls = p.under}
        where
          ring = ringAt high
  lift (find (works pull) (map planAt (justAbove least)))

-- | Over a red block, and down behind it.
fence :: Pull -> Draw Plan
fence pull@Pull{site} = do
  p <- passage pull
  deep <- within 1.5 5
  (best, least, past) <- highestOver pull p (p.start + deep + playerRadius)
  let way = best{end = past + 3}
  flight <- lift (flown (levelWith pull [] [p.hanging] Nothing) p.under way)
  -- It comes down soon, and far if it starts high up, as the other kinds only work lower.
  high <- floorAt <$> oneOf [q.pos.y | q <- drop past (take (longest - way.after) flight), q.pos.y < least - 1, from.y <= 4 || q.pos.y < from.y - 6]
  (_, spot) <- lift (landsOn high past flight)
  let ring = withY high spot
  stand <- standFor pull 0.6 ring
  let planAt top = do
        block <- slabAt pull 0 (top - 0.05) p.start (p.start + deep)
        cap <- slabAt pull (top - 0.4) top (p.start - 0.05) (p.start + deep + 0.05)
        pure (bare pull way ring){stand, needed = [p.hanging, obstacle block], red = [cap], pulls = p.under}
  lift (find (works pull) (mapMaybe planAt (justAbove least)))
  where
    from = (startOf site).cpCentre

-- * What they share

-- | The way out of the end of a GA that gets the most of something, found by climbing from the best launch, and how
-- much of it those get at least that are a bit off. Those that are further off must get less.
most :: Pull -> [PlayerState] -> (Way -> Maybe Double) -> Draw (Way, Double)
most pull@Pull{site, theme} pulls measure = do
  let starts = map (wayOut pull (length pulls - slackOf site)) theme.launches
      climbed known change = foldl' better known (change (fst known))
  first <- lift (listToMaybe starts)
  let (way, least) = foldl' climbed (foldl' better (first, 0) starts) changes
  guard (least > 0 && all (\off -> score (later off way) < least - 0.02) [site.beyond, -site.beyond])
  pure (way, least)
  where
    score = fromMaybe (-1) . measure
    better known way = let least = sure (snd known) way in if least > snd known then (way, least) else known
    -- Also when it is a bit off, unless it isn't above that anyway.
    sure known way = foldl' (\least off -> if least > known then min least (score off) else least) (1 / 0) (offsOf site way)
    changes = [tilt 15, shift, tilt 8, tilt 4, tilt 2, shift, tilt 1]
    tilt by way = [tilted (a * pi / 180) way | a <- [-by, by]]
    shift way = [later (-1) way, later 1 way]

-- | Where to put an edge that players just get over, from the hardest place on.
justAbove :: Double -> [Double]
justAbove least = map (least +) [0.4, 0.3 .. -0.4]

-- | How far a place is along a section.
along :: Pull -> Vec -> Double
along pull p = dot (p - (startOf pull.site).cpCentre) (dirOf pull.yaw 0)

-- | A slab across a section, from one height to another and from one distance to another. It is so wide that nobody
-- gets around it.
slabAt :: Pull -> Double -> Double -> Double -> Double -> Maybe Poly
slabAt pull bottom top near far = cuboid pull.yaw middle (V3 30 ((top - bottom) / 2) ((far - near) / 2))
  where
    middle = withY ((bottom + top) / 2) ((startOf pull.site).cpCentre + ((near + far) / 2) *^ dirOf pull.yaw 0)

-- | A height, or the ground if it is about there.
floorAt :: Double -> Double
floorAt y = if y < 1 then 0 else y

-- | What a checkpoint stands on, if that isn't the ground: a slab on a pole, or a column with so many corners.
standFor :: Pull -> Double -> Vec -> Draw [Obstacle]
standFor pull wider ring = (\corners -> shaped pull wider corners ring) <$> shapeOf

shapeOf :: Draw (Maybe Int)
shapeOf = oneOf [Nothing, Just 4, Just 6, Just 8]

shaped :: Pull -> Double -> Maybe Int -> Vec -> [Obstacle]
shaped pull wider corners ring = [obstacle part | ring.y > 0, Just part <- parts]
  where
    wide = (circleAt pull.site.h ring).cpRadius + wider
    parts = case corners of
      Just n -> [column n pull.yaw wide ring ring.y]
      Nothing -> [column 8 pull.yaw wide ring 0.6, column 6 pull.yaw 0.7 (ring - V3 0 0.6 0) (ring.y - 0.6)]
