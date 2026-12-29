-- | Procedural maps: courses of random sections as the player wants them. The generator plays a random
-- way in the sim, puts the next checkpoint where that lands, and builds what is in the way of others
-- around it. It throws a section away when that way allows more than it should, or when a player who
-- steers has an easier one ("Mparkour.Steer").
module Mparkour.Procedural (
  Recipe (..),
  defaultRecipe,
  Tech (..),
  techName,
  Making (..),
  Stage (..),
  buildMap,
  portionOf,
  marginsOf,
  sectionsOf,
) where

import Control.Monad (guard)
import Data.Ix (Ix, range)
import Data.List (scanl', uncons, unfoldr, zipWith4, (!?))
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Mparkour.Clearance (Block (..))
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Infinite (Infinite (..), column, cuboid, newInfinite, pave, pick)
import Mparkour.Level
import Mparkour.Math
import Mparkour.Reach (Obstacle (..), margin, obstacle)
import Mparkour.Sim
import Mparkour.Steer
import Mparkour.Ways
import System.Random (mkStdGen, randomRs, splitGen)

-- | What a map should be like. The same recipe always gives the same map.
data Recipe = Recipe
  { mapNumber :: Int
  -- ^ Another one gives another map.
  , sections :: Int
  , easiest :: Double
  -- ^ The difficulty of the first section, from 1 on.
  , hardest :: Double
  -- ^ That of the last one.
  , turns :: Double
  -- ^ How much the course winds: 1 as it usually does, 0 not at all.
  , heights :: Double
  , obstacles :: Double
  , allowed :: Set Tech
  -- ^ What the ways through the sections may need.
  }
  deriving stock (Show, Read, Eq)

defaultRecipe :: Recipe
defaultRecipe = Recipe{mapNumber = 1, sections = 8, easiest = 1, hardest = 8, turns = 1, heights = 1, obstacles = 1, allowed = Set.fromList (range (minBound, maxBound))}

data Tech = Slingshot | SlingDown | SuperJump | CancelGa | CrouchGa | ReverseCrouchGa | BunnyHop
  deriving stock (Show, Read, Eq, Ord, Ix, Bounded)

techName :: Tech -> String
techName = \case
  Slingshot -> "Slingshot"
  SlingDown -> "Slingdown"
  SuperJump -> "Superjump"
  CancelGa -> "Cancel"
  CrouchGa -> "Crouch GA"
  ReverseCrouchGa -> "Reverse crouch GA"
  BunnyHop -> "Bhop"

-- | A map in the making.
data Making = Making
  { soFar :: Infinite
  -- ^ Its level so far, and the ground.
  , made :: [Stage]
  -- ^ Its sections, newest first.
  , steps :: Int
  -- ^ The steps of work since the last one.
  }

-- | A section with its solids, and the way through it that it is made around.
data Stage = Stage
  { from :: Checkpoint
  , crystal :: Vec
  , to :: Checkpoint
  , platform :: [Obstacle]
  -- ^ What its checkpoint stands on, if that isn't the ground.
  , blocks :: [Obstacle]
  -- ^ What is in the way.
  , route :: Route
  , flights :: [[Vec]]
  -- ^ Where the player is when they are off by as much as they may be.
  }

-- | The map of a recipe: what there is of it after each step of work, and in the end all of it.
buildMap :: GaCurve -> Recipe -> [Making]
buildMap curve recipe = scanl' (\m -> maybe m{steps = m.steps + 1} (`add` m)) opening (sectionsOf curve recipe)
  where
    opening = Making{soFar = blank{level = blank.level{levelName = "Procedural map", checkpoints = [firstOf recipe], gaCurve = curve}}, made = [], steps = 0}
    blank = newInfinite 0 (mkStdGen 0)

firstOf :: Recipe -> Checkpoint
firstOf recipe = circle (hardnessOf recipe.easiest) 0

add :: Stage -> Making -> Making
add s m = Making{soFar = pave s.to.cpCentre m.soFar{level = longer}, made = s : m.made, steps = 0}
  where
    l = m.soFar.level
    longer =
      l
        { solids = l.solids ++ map (Solid Ground . (.poly)) (s.platform ++ s.blocks)
        , crystals = l.crystals ++ [Crystal s.crystal (Turn (length l.checkpoints - 1) 0)]
        , checkpoints = l.checkpoints ++ [s.to]
        }

-- | How much of a map is there, up to 1. Nobody knows how many tries a section takes, so within
-- one this only gets closer and closer to all of it. Most take about 2000 steps.
portionOf :: Recipe -> Making -> Double
portionOf recipe m = (fromIntegral (length m.made) + tried / (tried + 2000)) / fromIntegral recipe.sections
  where
    tried = fromIntegral m.steps

-- | How many ways are tried from each GA, and for how many tries a section keeps its look and techs. Some
-- fit in less often than others.
tosses, patient :: Int
tosses = 8
patient = 240

-- | The sections of a map, with a 'Nothing' for each step of work before each.
sectionsOf :: GaCurve -> Recipe -> [Maybe Stage]
sectionsOf curve recipe = go (mkStdGen recipe.mapNumber) [] 1
  where
    go gen before n
      | n > recipe.sections = []
      | otherwise = untilOne (concat (zipWith4 tried [0, tosses ..] rooms looks (gensFrom tries)))
      where
        untilOne = \case
          Just s : _ -> Just s : go later (take 4 (s : before)) (n + 1)
          Nothing : more -> Nothing : untilOne more
          [] -> []
        (now, later) = splitGen gen
        (kinds, tries) = splitGen now
        gensFrom = unfoldr (Just . splitGen)
        looks = concatMap (replicate (patient `div` tosses) . randomRs (0, 1)) (gensFrom kinds)
        h = hardnessIn recipe $ lerp recipe.easiest recipe.hardest (fromIntegral (n - 1) / fromIntegral (max 1 (recipe.sections - 1)))
        -- Some recipes leave an easier way nearly everywhere, so it asks for less in time.
        eased = iterate (* 1.15) 1
        patience = 20 + round (min 1 recipe.obstacles * harder 280 1500 4000 h) :: Int
        rooms = concat [replicate (patience `div` tosses) (tooFar e h, launchesFor Room{window = round (e * steady h), aim = aimAt h}) | e <- eased]
        -- Sections in a row look different.
        style = snd (properFraction (0.4 * fromIntegral n + 0.17 * fromIntegral recipe.mapNumber :: Double) :: (Int, Double))
        -- Several tries with the same GA, which takes longer than the rest to work out.
        tried count (beyond, launches) kind gen' = concatMap ((Nothing :) . maybe [] (checked launches)) (tossed (map (randomRs (0, 1)) (take tosses (gensFrom own))))
          where
            tossed = candidates curve recipe h beyond before (if count < patient then style : drop 1 kind else kind) (randomRs (0, 1) place)
            (place, own) = splitGen gen'
    checked launches (s, level, solids)
      | launches.room.window > 34 = [Just s]
      | otherwise = map (const Nothing) hard ++ [Just s | null easy]
      where
        (hard, easy) = break id (easily launches level solids s.crystal)

-- | Without climbs a section can't get harder than this: glides forgive too much.
climbs :: Recipe -> Bool
climbs recipe = recipe.heights > 0 && any (`Set.member` recipe.allowed) [Slingshot, SuperJump]

played :: Level -> [PlayerState] -> Way -> Maybe [PlayerState]
played level pulled way = arrives . flownOn level way =<< pulled !? (way.after - 1)

-- | How hard a difficulty is: 0 for 1, 1 for 10, and from there on twice as much harder with each.
hardnessOf :: Double -> Double
hardnessOf difficulty = if h < 1 then h else 2 * h - 1
  where
    h = (difficulty - 1) / 9

-- | How hard the sections of a recipe are at a difficulty.
hardnessIn :: Recipe -> Double -> Double
hardnessIn recipe = (if climbs recipe then id else min 0.5) . hardnessOf

-- | What a difficulty means in a recipe: for about how many milliseconds a launch works, and how many meters
-- wide the checkpoint is.
marginsOf :: Recipe -> Double -> (Double, Double)
marginsOf recipe difficulty = (fromIntegral (2 * tooFar 1 h - 1) * tickMs, 2 * (circle h 0).cpRadius)
  where
    h = hardnessIn recipe difficulty

-- | From the first number toward the second, which is at hardness 1, and on to the third.
harder :: Double -> Double -> Double -> Double -> Double
harder a b c h = if h < 1 then lerp a b h else lerp c b (0.5 ** (h - 1))

-- | In how many ticks the way of a section may work, and in how many a launch may for a player who steers. In
-- the end only the exact tick is good.
tooEasy, steady :: Double -> Double
tooEasy h = 2 + 16.8 * 0.41 ** h
steady h = max 2 (24 * 0.3 ** (h - 1))

-- | By how many ticks a launch must be off to fail, with the time for it eased by a factor.
tooFar :: Double -> Double -> Int
tooFar eased h = max 1 (round (eased * tooEasy h) `div` 2)

-- | How far off the player may be with a launch that works, in ticks and in radians.
slackAt :: Double -> Int
slackAt h = ticksIn (if h < 1 then 0.09 * 3 ** (-h) else 0.03 * 0.5 ** (h - 1))

aimAt :: Double -> Double
aimAt h = max 1 (3 * 0.6 ** h) * pi / 180

-- | How far the way through a section stays away from solids.
roomAt :: Double -> Double
roomAt = harder margin 0.15 0.05

circle :: Double -> Vec -> Checkpoint
circle h at = Checkpoint{cpCentre = at, cpRadius = if h < 1 then lerp 3.5 2 h else max 0.9 (2 * 0.8 ** (h - 1)), cpGa = Uses 1, cpHint = ""}

-- | A way that a section can be made around: where it lands, and what it needs besides a platform there.
data Plan = Plan {way :: Way, spot :: Vec, needed :: [Poly]}

-- | A section around a random way through it, from random numbers between 0 and 1: first the way,
-- then the checkpoint where that lands, and then what is in the way of others. Takes the ticks
-- that a launch may not be off by, the sections before it, the numbers for its look and techs, and
-- those for its place. Also gives the level with only this section, and its solids.
candidates :: GaCurve -> Recipe -> Double -> Int -> [Stage] -> [Double] -> [Double] -> [[Double]] -> [Maybe (Stage, Level, [Obstacle])]
candidates curve recipe h beyond before kinds place = map $ \case
  r1 : r2 : r3 : r4 : r5 : r6 : more | steps > 0 -> do
    Plan{way, spot, needed} <- (if edge then climb else hop) (aimed r1) r2 r3 r4 r5
    let wide = if edge then 0.2 else 0.6
        ring = circle h spot
        -- Only the near edge of a high or far top is in reach.
        to = if edge then ring{cpCentre = spot + (ring.cpRadius - if roofed then 0.05 + 0.6 * r4 else 0.3) *^ dirOf yaw 0} else ring
        platform
          | spot.y <= 0 = []
          -- A slab on a pole.
          | r6 < 0.4 = built [column 8 yaw (to.cpRadius + wide) 0 to.cpCentre 0.6, column 6 yaw 0.7 0 (to.cpCentre - V3 0 0.6 0) (spot.y - 0.6)]
          | otherwise = built [column (pick r6 4 [6, 8]) yaw (to.cpRadius + wide) 0 to.cpCentre spot.y]
        base = platform ++ map obstacle needed
        playedIn solids = played (levelOf (ground : solids) (Just to)) pulled
        offs = way : [way{after = way.after + t} | slack > 0, t <- [-slack, slack]] ++ [way{heading = yaw + a} | a <- [-aim, aim]] ++ [way{move = Sling (pitch + a)} | Sling pitch <- [way.move], a <- [-aim, aim]]
        tight play = not (any (\off -> isJust (play way{after = way.after + off})) [beyond, -beyond])
    guard (edge || norm (horizontal (spot - from.cpCentre)) > if steep way.move then 11 else 14)
    guard (all (\c -> norm (horizontal (c.cpCentre - to.cpCentre)) > c.cpRadius + to.cpRadius + (if spot.y > c.cpCentre.y + 3 then 3 else 8)) circles)
    flown' <- traverse (playedIn base) offs
    -- A climb needs nothing in the way of the others.
    guard (not edge || tight (playedIn base))
    let flights = map (map (.pos)) (pulled : flown')
        -- Where the player is on their way, and not just going up.
        along = [p | p <- concat (take 1 flown'), norm (horizontal p.vel) > 3, all (\c -> norm (horizontal (p.pos - c.cpCentre)) > c.cpRadius + 1.5) [from, to]]
        gates = [gate h style (pick a [Below] sides) (drop 1 flights) rs p | a : b : rs <- take (4 * count) (chunksOf 9 more), p <- take 1 (drop (floor (b * fromIntegral (length along))) along)]
        -- They leave room around the checkpoints, and aren't in the way of the GA, the flights or the
        -- next crystals.
        harmless new = not (null new) && all (\o -> all (clearOf o) (to : circles) && not (any (\(eyes, there) -> segmentHitsPoly eyes there o.poly) (map (,crystal) sights ++ ahead))) new && not (any (touches (roomAt h) new) flights)
        ahead = [(eyes, eyes + 12 *^ dirOf (recipe.turns * a) b) | let eyes = to.cpCentre + V3 0 crouchHeight 0, a <- [-1, 0, 1], b <- [0.2, 0.7]]
        count = floor (recipe.obstacles * (harder 2 3 4 h + 0.9 * r5 - 0.3 * r4)) :: Int
        kept = take count (filter harmless (map built gates))
        blocks = map obstacle needed ++ concat kept
        solids = ground : platform ++ blocks ++ old
        level = levelOf solids (Just to)
    guard (length kept >= min 2 (count `div` 2))
    guard (tight (played level pulled))
    -- The GA and the sections before are as they were.
    guard (map (.pos) (take way.after (gaFrom level standing crystal opener)) == map (.pos) (take way.after pulled))
    guard (not (any (any (touches 0 (platform ++ blocks)) . (.flights)) before))
    states <- traverse (played level pulled) offs
    flight <- listToMaybe states
    pure (Stage{from, crystal, to, platform, blocks, route = routeOf way pulled flight, flights}, level, solids)
  _otherwise -> Nothing
  where
    aimed r = Way{start = opener, after = 0, heading = yaw, move = moveAt r, bhop = Nothing, end = if steep (moveAt r) then 1 else maxBound}
    -- A flight that ends on the ground or on a platform, maybe after a bhop off the ground or off a pillar.
    hop begin r2 r3 r4 r5 = do
      let after = soonest + 3 * floor (r2 * fromIntegral steps)
      q <- pulled !? (after - 1)
      let glide = flownOn empty begin q
          top = highestOf glide
          -- An end of a glide after some time, by a number. Long glides are no fun.
          endOf states first r = if steep begin.move && first == 0 then 1 else first + peakAt (drop first states) + 1 + ticksIn (r * harder 1 0.5 0.2 h)
          pad = if r3 < 0.5 && top < 6 then 0 else lerp (max 1 (top - 5)) (max 1 (top - 1)) r3
          ends = endOf glide 0 (r4 * r4)
          hopped = flownOn empty begin{end = ends} q
      bhop <- if bhops then (\(landing, _) -> Just (ends, landing - 2)) <$> landsOn pad ends hopped else Just Nothing
      let needed = [poly | pad > 0, Just (_, press) <- [bhop], p <- take 1 (drop (press + 2) hopped), Just poly <- [column 8 yaw (harder 3 1.6 1.3 h) 0 (withY pad p.pos) pad]]
          room = empty{solids = empty.solids ++ map (Solid Ground) needed}
          bounced = if bhops then flownOn room begin{after, bhop} q else glide
          again = maybe 0 ((+ 3) . snd) bhop
          peak = highestOf (drop again bounced)
          high = floorAt $ if r5 < 0.2 || recipe.heights <= 0 then 0 else lerp (max 1 (harder 1 1 (peak - 2) h)) (peak - harder 1 0.5 0.1 h) ((r5 - 0.2) / 0.8)
          way = begin{after, bhop, end = endOf bounced again r4}
      guard (not bhops || any (uncurry bhopped) (take 9 (drop (again - 6) (zip bounced (drop 1 bounced)))))
      guard (high <= recipe.heights * harder 7 14 30 h)
      (_, spot) <- landsOn high (max again way.end) (flownOn room way q)
      pure Plan{way, spot = withY high spot, needed}
    -- The end of what can be reached from a short GA: only the last launches get up to a high top, or far
    -- under a low roof.
    climb begin r2 r3 r4 r5
      | roofed = do
          let after = length pulled - slack - floor (20 * r2)
          q <- pulled !? (after - 1)
          let glide = flownOn empty begin q
              top = highestOf glide
              high = floorAt (top - 0.5 - 2 * r3)
          (end, spot) <- landsOn high 0 glide
          pure Plan{way = begin{after, end}, spot = withY high spot, needed = maybeToList (cuboid yaw (withY (top + standHeight + roomAt h + 2.02) (q.pos + (3 - 3 * r5) *^ dirOf yaw 0)) (V3 12 2 (6 + 3 * r5)))}
      | otherwise = do
          let after = length pulled - slack - floor (r2 * fromIntegral (beyond - slack))
          q <- pulled !? (after - 1)
          early <- pulled !? max 0 (after - beyond - 1)
          -- Those who launch earlier stay below it.
          let lowest = lift + reached begin.move early
              highest = reached begin.move q + lift - 0.06
              high = lerp lowest highest r3
          guard (lowest < highest)
          let (rise, fall) = splitAt (peakAt glide) glide
              glide = flownOn empty begin q
              -- The top's edge can still catch the player there.
              near = takeWhile ((> high - lift + 0.05) . (.pos.y)) fall
              late = floor (r4 * fromIntegral (length near))
          p <- near !? late
          pure Plan{way = begin{after, end = length rise + late}, spot = withY high p.pos, needed = []}
    floorAt y = if y < 1 then 0 else y
    built = map obstacle . catMaybes
    circles = from : map (.from) before
    slack = min (beyond - 1) (slackAt h)
    -- A way that works with twice as much room to aim is too easy.
    aim = aimAt h * 2 / 3
    number i = fromMaybe 0 (place !? i)
    kind i = fromMaybe 0 (kinds !? i)
    has tech = Set.member tech recipe.allowed
    from = maybe (firstOf recipe) (.to) (listToMaybe before)
    edge = climbs recipe && kind 5 < 1.6 * (h - 0.2) * recipe.heights
    roofed = edge && has Slingshot && kind 6 < 0.9 - 0.5 * h
    bhops = kind 3 < 0.3 && has BunnyHop && not edge
    style = pick (kind 0) Walls [Towers, Wings, Blocks, Beams]
    sides = [[Above], [OnLeft], [OnRight], [Below, OnLeft], [Below, OnRight], [OnLeft, OnRight], [Below, Above, OnLeft], [Below, Above, OnRight], [OnLeft, OnRight, Above], [Below, Above, OnLeft, OnRight]]
    yaw = recipe.turns * lerp (-1) 1 (number 0) * harder 0.4 1.1 1.3 h
    -- A crouch GA gets highest.
    opener = if edge && not roofed && has CrouchGa && kind 1 < 0.8 then crouchGa else pick (kind 1) plain ([crouchGa | has CrouchGa] ++ [reverseCrouchGa | has ReverseCrouchGa])
    moveAt r = maybe (Sling 0) (uncurry (pick (kind 2))) (uncons moves)
      where
        slings
          | roofed = [-20, -15 .. 25]
          | edge = [70, 60, 45]
          | otherwise = [10, 20, 30, -10, 45]
        moves = [Sling (pick r 0 slings * pi / 180) | has Slingshot] ++ [Superjump (ticksIn (pick r 0.5 [0.03, 0.9])) | has SuperJump, not roofed] ++ (if edge then [] else [Sling (pick r (-50) [-40, -45, -60, -70] * pi / 180) | has SlingDown] ++ [Cancel | has CancelGa])
    steep = \case
      Sling pitch -> pitch < -0.6
      _other -> False
    -- The crystal is off to one side by an angle, further off in later sections.
    angle = yaw + (if number 1 < 0.5 then -1 else 1) * number 2 * (if edge then 0.6 else harder 0.3 1.1 1.4 h)
    crystalAt far = from.cpCentre + far *^ dirOf angle 0 + V3 0 (uncurry lerp (if steep (moveAt 0) then (4, 12) else if opener == crouchGa then (1.2, 3) else (2, 7)) (number 4)) 0
    -- At the edge GA is over as soon as launches have their full speed, so that each tick before is worse.
    crystal = crystalAt (if edge then fst (foldr (const halved) (gaMinRange, 15) [1 .. 7 :: Int]) else lerp 11 (harder 17 22 26 h) (number 3))
    halved (near, far) = if lasts then (near, middle) else (middle, far)
      where
        middle = (near + far) / 2
        lasts = length (pulledTo (concatMap (.platform) (take 1 before)) (crystalAt middle)) > charged - 1 + floor (harder 4 3 1 h * number 3) - floor (0.4 * fromIntegral charged * number 5)
    -- What was there before, and the ground.
    old = concatMap (\s -> s.platform ++ s.blocks) before
    ground = maybe (error "no ground") obstacle (cuboid 0 (withY (-1) from.cpCentre) (V3 200 1 200))
    levelOf = levelTo crystal
    levelTo at solids to = emptyLevel{solids = map (Solid Ground . (.poly)) solids, crystals = [Crystal at (Turn 0 0)], checkpoints = from : maybeToList to, gaCurve = curve}
    empty = levelOf (ground : old) Nothing
    standing = standingAt (levelTo 0 [] Nothing) 0
    -- From where they look at the crystal, crouched or not.
    sights = [eyePos standing, eyePos standing{height = crouchHeight}]
    pulled = pulledTo old crystal
    pulledTo solids at = gaFrom (levelTo at (ground : solids) Nothing) standing at opener
    -- The first launch that is tried, and how many more until GA arrives.
    soonest = ticksIn 0.24
    steps = (length (takeWhile (any ((<= 0) . (.gaCoast)) . (.ga)) pulled) - soonest) `div` 3
    clearOf o c = distanceTo o.poly c.cpCentre > c.cpRadius + 0.5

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

-- | Whether a player who is at these places gets closer to a solid than that.
touches :: Double -> [Obstacle] -> [Vec] -> Bool
touches room solids = any (\p -> any (\o -> p.y < o.block.top && p.y > o.block.bottom + margin - room && all (\(out, offset) -> dot out p < offset - margin + room) o.faces) solids)

chunksOf :: Int -> [a] -> [[a]]
chunksOf n = takeWhile (not . null) . map (take n) . iterate (drop n)

-- | What a section's obstacles look like.
data Look
  = -- | Broad walls.
    Walls
  | -- | Thick towers of any number of sides, up from the ground or hanging down.
    Towers
  | -- | Walls that are swept back or forward, like a V.
    Wings
  | -- | Deep blocks to skim over or fly along.
    Blocks
  | -- | Thin posts and beams.
    Beams
  deriving stock (Show, Eq)

data Side = OnLeft | OnRight | Above | Below

-- | Something at a place in the way of everything but these flights. It is on some sides of them, more or
-- less close.
gate :: Double -> Look -> [Side] -> [[Vec]] -> [Double] -> PlayerState -> [Maybe Poly]
gate h style sides flights numbers p = case numbers of
  turned : r1 : r2 : r3 : r4 : r5 : r6 : _ -> concatMap part sides
    where
      -- Straight across the flight, or at an angle to it.
      facing = atan2 (-p.vel.x) (-p.vel.z) + (if abs (turned - 0.5) < 0.2 then 0 else 1.6 * (turned - 0.5))
      right = V3 (cos facing) 0 (-(sin facing))
      -- The sides aren't all at the same place along the flight.
      apart = (r6 - 0.5) * harder 6 3 2 h
      deep = case style of
        Blocks -> lerp 1 (harder 4 3 2 h) r1
        Beams -> 0.3
        _broad -> lerp 0.3 (harder 1 1 0.4 h) r1
      wide = lerp 5 (harder 8 12 16 h) r4 / 2
      round' = lerp 1 (harder 2.5 3.5 5 h) r4
      corners = pick r5 6 [4, 5, 8, 12]
      tall = harder 3 7 12 h
      spare r = roomAt h + 0.01 + r * harder 2.5 0.6 0 h
      part = \case
        OnLeft -> beside (-1) r2 apart
        OnRight -> beside 1 r3 (-apart)
        Below
          | low < 0.5 -> []
          | style == Towers -> [column corners facing round' 0 (spot apart 0 low) low]
          | otherwise -> [slab apart 0 0 (2 * wide) (if style == Beams then low - 0.5 else 0) low]
          where
            low = (fst (around apart (if style == Towers then round' else deep))).y - spare r2
        Above
          | style == Towers -> [column corners facing round' 0 (spot (-apart) 0 (high + tall)) tall]
          | otherwise -> [slab (-apart) 0 0 (2 * wide) high (high + if style == Beams then 0.5 else tall)]
          where
            high = (snd (around (-apart) (if style == Towers then round' else deep))).y + standHeight + spare r3
      -- To the left (-1) or the right (1), up from the ground.
      beside side r along = case style of
        Towers -> [post round']
        Beams -> [post 0.4]
        Wings -> let sweep = if r5 < 0.5 then 0.7 else -0.7 in [slab (along + wide * sin sweep) (-(side * sweep)) (edge + side * (wide * cos sweep + deep * sin (abs sweep))) wide 0 top]
        _straight -> [slab along 0 (edge + side * wide) wide 0 top]
        where
          post size = column corners (facing + pi / 2) size 0 (spot along (edge + side * size) top) top
          (least, most) = around along (case style of Towers -> round'; Beams -> 0.4; _broad -> deep)
          edge = (if side < 0 then least.x else most.x) + side * (playerRadius + spare r)
          top = most.y + standHeight + 1 + 5 * r1
      spot along beside' y = withY y (p.pos + along *^ dirOf facing 0 + beside' *^ right)
      slab along turn beside' half y0 y1 = cuboid (facing - turn) (spot along beside' ((y0 + y1) / 2)) (V3 half ((y1 - y0) / 2) deep)
      -- The box around the feet while they are this close to a place along the flight: x is to the right.
      around along d = (foldl' vmin (V3 (1 / 0) (1 / 0) 0) box, foldl' vmax (V3 (-(1 / 0)) (-(1 / 0)) 0) box)
        where
          box = [q | q <- places, abs (q.z - along) < d + playerRadius + roomAt h]
      places = [V3 (dot right off) feet.y (dot (dirOf facing 0) off) | feet <- concat flights, let off = feet - p.pos, abs off.x < 12, abs off.z < 12]
  _tooFew -> []
