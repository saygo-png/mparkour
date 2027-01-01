-- | What a procedural map should be like, and what its difficulty means.
module Mparkour.Recipe where

import Data.Set qualified as Set
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Track
import Mparkour.Ways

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
defaultRecipe = Recipe{mapNumber = 1, sections = 8, easiest = 1, hardest = 8, turns = 1, heights = 1, obstacles = 1, allowed = Set.fromList every}

-- | The course of infinite mode with a number: it never ends, and is an easy one of slingshots to relax on. It gets
-- closer and closer to the last difficulty.
endlessRecipe :: Int -> Recipe
endlessRecipe mapNumber = defaultRecipe{mapNumber, sections = maxBound, hardest = 3, allowed = one Slingshot}

endless :: Recipe -> Bool
endless recipe = recipe.sections == maxBound

data Tech = Slingshot | SlingDown | SuperJump | CancelGa | CrouchGa | ReverseCrouchGa | BunnyHop
  deriving stock (Show, Read, Eq, Ord, Ix, Bounded)

techName :: Tech -> Text
techName = \case
  Slingshot -> "Slingshot"
  SlingDown -> "Slingdown"
  SuperJump -> "Superjump"
  CancelGa -> "Cancel"
  CrouchGa -> "Crouch GA"
  ReverseCrouchGa -> "Reverse crouch GA"
  BunnyHop -> "Bhop"

-- | Without climbs a section can't get harder than this: glides forgive too much.
climbs :: Recipe -> Bool
climbs recipe = recipe.heights > 0 && any (`Set.member` recipe.allowed) [Slingshot, SuperJump]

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
marginsOf recipe difficulty = (fromIntegral (2 * tooFar 1 h - 1) * tickMs, 2 * (circleAt h 0).cpRadius)
  where
    h = hardnessIn recipe difficulty

-- | From the first number toward the second, which is at hardness 1, and on to the third.
harder :: Double -> Double -> Double -> Double -> Double
harder a b c h = if h < 1 then lerp a b h else lerp c b (0.5 ** (h - 1))

-- | By how many ticks a launch must be off to fail, with the time for it eased by a factor. In the end only the
-- exact tick is good.
tooFar :: Double -> Double -> Int
tooFar eased h = max 1 (round (eased * (2 + 16.8 * 0.41 ** h)) `div` 2)

-- | How far off the player may be with a launch that works, in ticks and in radians.
slackAt :: Double -> Int
slackAt h = ticksIn (if h < 1 then 0.09 * 3 ** (-h) else 0.03 * 0.2 ** (h - 1))

aimAt :: Double -> Double
aimAt h = max 1 (3 * 0.6 ** h) * pi / 180

-- * What gets harder, at a hardness. All in metres where it isn't said

-- | How far the way through a section stays away from solids, and how much further from obstacles at most.
roomAt, spareAt :: Double -> Double
roomAt = harder 0.25 0.15 0.05
spareAt = harder 2.5 0.6 0

-- | How far a section may turn off the course, and its crystals off the section, in radians.
turnAt, asideAt :: Double -> Double
turnAt = harder 0.4 1.1 1.3
asideAt = harder 0.3 0.8 1

-- | How high up a checkpoint may be.
heightAt :: Double -> Double
heightAt = harder 7 14 14

-- | The longest glide after a flight's peak, in seconds.
glideAt :: Double -> Double
glideAt = harder 1 0.5 0.2

-- | How wide the top of a pillar for a bhop is, from its middle.
pillarAt :: Double -> Double
pillarAt = harder 3 1.6 1.3

-- | Whether there are gates. A gate leaves the flights of a way so much room up and down, and they may be so far
-- apart there.
hasGates :: Double -> Bool
hasGates = (>= 0.3)

gateRoomAt, gateSpreadAt :: Double -> Double
gateRoomAt = harder 0.1 0.08 0.04
gateSpreadAt = harder 3 2.4 0.25

-- | The fewest and the most groups of obstacles in a section, if both are rounded down.
obstaclesAt :: Double -> (Double, Double)
obstaclesAt h = (harder 1.7 1 1 h, harder 2.9 3 4 h)

-- | How far apart along the flight the sides of such a group may be.
apartAt :: Double -> Double
apartAt = harder 6 3 2

-- | The largest obstacles: how wide walls are, how thick towers are from their middle, how tall what hangs down is, and
-- how deep blocks and walls are.
widthAt, thicknessAt, tallnessAt, blockDepthAt, wallDepthAt :: Double -> Double
widthAt = harder 8 12 16
thicknessAt = harder 2.5 3.5 5
tallnessAt = harder 3 7 12
blockDepthAt = harder 4 3 2
wallDepthAt = harder 1 1 0.4
