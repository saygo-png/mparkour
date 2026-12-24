-- | Levels: a list of solid records plus trigger records (AGENTS.md section 10).
-- The renderer and the physics are both generated from this one list.
module Mparkour.Level (
  Material (..),
  Solid (..),
  Crystal (..),
  Turn (..),
  Checkpoint (..),
  GaLimit (..),
  addUses,
  GaCurve (..),
  defaultGaCurve,
  OrbKind (..),
  Orb (..),
  Level (..),
  Difficulty (..),
  difficultyName,
  crystalPoly,
) where

import Data.Char (isUpper)
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Math

-- | The two kinds of surface. Only what you stand on matters.
data Material
  = -- | Standing on it outside a checkpoint circle sends you back to the last checkpoint.
    Ground
  | -- | Safe, but air physics: no friction, no jump or crouch. Stores a bhop.
    Slippery
  deriving stock (Show, Eq, Enum, Bounded)

data Solid = Solid
  { material :: Material
  , poly :: Poly
  }

-- | A place where the crystal can be. Each player has one crystal, the only GA
-- target, which moves between these ('Mparkour.Sim.activeCrystals'). It has no
-- collision and never blocks sight.
data Crystal = Crystal
  { crystalPos :: Vec
  , crystalTurn :: Turn
  -- ^ When the crystal comes here.
  }

-- | A moment in a run. Later moments compare greater.
data Turn = Turn
  { turnCheckpoint :: Int
  -- ^ The last checkpoint reached.
  , turnOrbs :: Int
  -- ^ Refresh orbs picked up since.
  }
  deriving stock (Show, Eq, Ord)

-- | What a crystal looks like, around its place.
crystalPoly :: Poly
crystalPoly = diamondPoly 0.45 0.75

-- | A flat circle on the ground: safe to stand in; the next one is reached by standing in it.
data Checkpoint = Checkpoint
  { cpCentre :: Vec
  -- ^ On the ground; also the respawn point.
  , cpRadius :: Double
  , cpGa :: GaLimit
  -- ^ GAs allowed in the section to the next checkpoint.
  , cpHint :: String
  -- ^ Shown as a hint.
  }

-- | GA uses per section.
data GaLimit = Uses Int | Unlimited
  deriving stock (Show, Eq)

addUses :: Int -> GaLimit -> GaLimit
addUses k = \case
  Uses n -> Uses (n + k)
  Unlimited -> Unlimited

-- | The shape of the GA flight (6.1). Part of the level so the tuning panel can change it live.
data GaCurve = GaCurve
  { gcSpeed :: Double
  -- ^ Flight speed (m/s).
  , gcAccel :: Double
  -- ^ How fast the velocity turns toward the flight direction (m/s²).
  , gcEase :: Double
  -- ^ Ease-out: how much slower per metre closer to the stop (1/s).
  , gcRelease :: Double
  -- ^ The speed on arrival, where GA stops pulling and the player falls (m/s).
  }
  deriving stock (Show, Read, Eq)

defaultGaCurve :: GaCurve
defaultGaCurve =
  GaCurve
    { gcSpeed = gaSpeed
    , gcAccel = gaAccel
    , gcEase = gaEase
    , gcRelease = gaRelease
    }

data OrbKind
  = -- | Gives a GA back and resets the cooldown.
    Refresh
  | -- | Must be collected before checkpoint n counts.
    RequiredFor Int
  deriving stock (Show, Eq)

data Orb = Orb
  { orbCentre :: Vec
  , orbRadius :: Double
  , orbKind :: OrbKind
  }

data Level = Level
  { levelName :: String
  , description :: String
  , difficulty :: Maybe Difficulty
  , solids :: [Solid]
  , crystals :: [Crystal]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  , gaCurve :: GaCurve
  }

-- | The Mercy parkour community's scale (https://mercyparkour.codes/extras).
data Difficulty
  = Beginner
  | Easy
  | LowIntermediate
  | Intermediate
  | HighIntermediate
  | Hard
  | VeryHard
  | Expert
  | SuperExpert
  deriving stock (Show, Eq, Ord, Enum, Bounded)

-- | In words, like "Low Intermediate".
difficultyName :: Difficulty -> String
difficultyName = drop 1 . concatMap (\c -> [' ' | isUpper c] <> [c]) . show
