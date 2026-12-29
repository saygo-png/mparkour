-- | Infinite mode: a course of random sections that get harder. "Mparkour.Reach" checks each
-- one, and what it can't get through with room to spare is thrown away.
module Mparkour.Infinite where

import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Reach
import Mparkour.Track
import System.Random (StdGen, randomRs, splitGen)

data Infinite = Infinite
  { track :: Track
  , latest :: [Stage]
  -- ^ The last sections, newest first: those near where the next one goes.
  , ahead :: Double
  -- ^ The yaw that the course follows.
  , gen :: StdGen
  }

-- | A section with its solids, and a way through it.
data Stage = Stage
  { section :: Section
  , platform :: [Obstacle]
  -- ^ What its checkpoint stands on, if that isn't the ground.
  , blocks :: [Obstacle]
  -- ^ What is in the way.
  , launch :: Launch
  , slack :: Slack
  -- ^ How far off the launch may be.
  }

-- | A new course that starts out in the direction of a yaw: a checkpoint without sections.
newInfinite :: Double -> StdGen -> Infinite
newInfinite ahead gen = Infinite{track = begun (circleAt 0 0) emptyLevel{levelName = "Infinite"}, latest = [], ahead, gen}

-- | Goes on with a new course until the rest is in the fog for a player who looks along it.
inFront :: Infinite -> Infinite
inFront = until (\i -> dot (end i) (dirOf i.ahead 0) > fogFar + 30) extend

-- | Adds a section while the course ends in sight of a player who looks around. Call it in
-- every tick, so that no frame has to add many.
keepAhead :: Vec -> Infinite -> Infinite
keepAhead player i
  | norm (end i - player) > outOfSight = i
  | otherwise = extend i

end :: Infinite -> Vec
end = maybe 0 (.section.to.cpCentre) . listToMaybe . (.latest)

extend :: Infinite -> Infinite
extend i = case mapMaybe (fits i) candidates of
  stage : _ -> i{track = extended (stage.platform ++ stage.blocks) [] stage.section.crystal stage.section.to i.track, latest = take 4 (stage : i.latest), gen = later}
  -- There is no end to the candidates.
  [] -> i
  where
    start = maybe (circleAt 0 0) (.section.to) (listToMaybe i.latest)
    (now, later) = splitGen i.gen
    candidates = map (candidate (hardnessOf i) i.ahead start . randomRs (0, 1)) (unfoldr (Just . splitGen) now)

-- | The section, if it can be done, fits in with the ones before it, and leaves those as
-- they can be done.
fits :: Infinite -> (Section, [Obstacle], [Obstacle]) -> Maybe Stage
fits i (section, platform, blocks) = do
  guard (all apart circles)
  launch <- solve solids slack section
  guard (all (\c -> all (clearOf c) (blocks ++ concatMap (.blocks) i.latest)) (section.to : circles))
  guard (all (\s -> forgiving solids s.slack s.section s.launch) i.latest)
  pure Stage{section, platform, blocks, launch, slack}
  where
    slack = slackAt (hardnessOf i)
    -- Where the earliest of these sections starts, and where each of them ends.
    circles = earliest.to{cpCentre = earliest.from} : map (.section.to) i.latest
    earliest = maybe section (.section) (listToMaybe (reverse i.latest))
    solids = platform ++ blocks ++ concatMap (\s -> s.platform ++ s.blocks) i.latest
    -- Too far to jump without GA.
    apart c = norm (horizontal (c.cpCentre - section.to.cpCentre)) > c.cpRadius + section.to.cpRadius + 8

-- | How hard the next section is: 0 for the first one, toward 1 for ones far in.
hardnessOf :: Infinite -> Double
hardnessOf i = 1 - exp (-(fromIntegral (length i.track.level.checkpoints - 1) / 15))

-- | How far off a launch may be, by the hardness.
slackAt :: Double -> Slack
slackAt h = Slack{timing = lerp 0.09 0.03 h, aim = lerp 5 1.5 h * pi / 180}

-- | A section made from random numbers between 0 and 1, with its platform and what is in
-- the way. It may be impossible.
candidate :: Double -> Double -> Checkpoint -> [Double] -> (Section, [Obstacle], [Obstacle])
candidate h ahead start = \case
  kind : turn : far : side : off : high : low : stand : r1 : r2 : r3 : r4 : more ->
    let yaw = ahead + lerp (-1) 1 turn * lerp 0.4 1.1 h
        V3 x0 floor0 z0 = start.cpCentre
        -- So far to the right and on to the next checkpoint, at this height.
        place x y z = V3 (x0 + x * cos yaw - z * sin yaw) y (z0 - x * sin yaw - z * cos yaw)
        -- A box in the way, from its left to its right and from one height to another.
        box z (left, right) (y0, y1) = cuboid yaw (place ((left + right) / 2) ((y0 + y1) / 2) z) (V3 ((right - left) / 2) ((y1 - y0) / 2) (lerp 0.4 1 r4))
        tower = kind > 0.85
        near = lerp 11 17 r1
        behind = near + lerp 1 3 r2
        distance = if tower then behind + lerp 6 9 far else lerp 20 (lerp 28 44 h) far
        -- The crystal is off to one side by an angle, further off in later sections.
        angle = if tower then 0 else (if side < 0.5 then -1 else 1) * off * lerp 0.3 1.1 h
        crystal = place (near * sin angle) (floor0 + lerp 3.5 7 high) (near * cos angle)
        floor1 = if low < 0.2 then 0 else lerp 1 (lerp 7 14 h) ((low - 0.2) / 0.8)
        to = circleAt h (place 0 floor1 distance)
        platform = standOf (if stand < 0.4 then Nothing else Just (pick stand 4 [6, 8])) yaw (to.cpRadius + 0.6) (0.25 * r3) to
        -- Half way there, and about as high as the player flies by.
        wallAt = distance * lerp 0.5 0.75 r2
        middle = lerp floor0 floor1 0.5
        sill = middle + lerp 1 (lerp 3 6 h) r3
        lintel = sill + lerp 6 3.5 h
        gap = lerp 5 2.6 h / 2
        wideWall = (-(lerp 5 9 r1), lerp 5 9 r1)
        -- Between two walls, under one, and over one.
        doors = [box wallAt (-gap - 7, -gap) (0, lintel + 2), box wallAt (gap, gap + 7) (0, lintel + 2)]
        under = box wallAt wideWall (lintel, lintel + 3)
        over = box wallAt wideWall (0, sill)
        blocks
          | tower = [box behind (-10, 10) (0, floor0 + lerp 7 (lerp 9 13 h) r3)]
          | otherwise =
              pick
                (kind / 0.85)
                []
                [ [box wallAt wideWall (0, middle + lerp 3 (lerp 5 10 h) r3)]
                , [under, over]
                , doors
                , [under, over] ++ doors
                , [under]
                , pillars more
                , pillars more
                ]
        -- A few pillars of all kinds around the way.
        pillars = take 5 . unfoldr (\case x : z : y : size : shape : rest -> Just (pillar x z y size shape, rest); _few -> Nothing)
        pillar x z y size shape =
          let tall = middle + lerp 1 10 y
           in column (pick shape 3 [4, 5, 8]) (yaw + 6 * size) (lerp 0.5 1.8 size) (0.2 * y) (place (lerp (-8) 8 x) tall (distance * lerp 0.25 0.8 z)) tall
     in (Section{from = start.cpCentre, crystal, to}, map obstacle (catMaybes platform), map obstacle (catMaybes blocks))
  _tooFew -> (Section start.cpCentre 0 start, [], [])
