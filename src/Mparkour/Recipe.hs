-- | What a procedural map should be like, and what its difficulty means.
module Mparkour.Recipe (
  Recipe (..),
  defaultRecipe,
  Tech (..),
  techName,
  climbs,
  hardnessIn,
  marginsOf,
  harder,
  steady,
  tooFar,
  slackAt,
  aimAt,
  roomAt,
  circle,
) where

import Data.Ix (Ix, range)
import Data.Set (Set)
import Data.Set qualified as Set
import Mparkour.Config
import Mparkour.Level
import Mparkour.Math
import Mparkour.Reach (margin)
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
steady h = max 8 (24 * 0.3 ** (h - 1))

-- | By how many ticks a launch must be off to fail, with the time for it eased by a factor.
tooFar :: Double -> Double -> Int
tooFar eased h = max 1 (round (eased * tooEasy h) `div` 2)

-- | How far off the player may be with a launch that works, in ticks and in radians.
slackAt :: Double -> Int
slackAt h = ticksIn (if h < 1 then 0.09 * 3 ** (-h) else 0.03 * 0.2 ** (h - 1))

aimAt :: Double -> Double
aimAt h = max 1 (3 * 0.6 ** h) * pi / 180

-- | How far the way through a section stays away from solids.
roomAt :: Double -> Double
roomAt = harder margin 0.15 0.05

circle :: Double -> Vec -> Checkpoint
circle h at = Checkpoint{cpCentre = at, cpRadius = if h < 1 then lerp 3.5 2 h else max 0.9 (2 * 0.8 ** (h - 1)), cpGa = Uses 1, cpHint = ""}
