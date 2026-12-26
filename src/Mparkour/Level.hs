-- | What a level is made of (AGENTS.md section 10).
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
  emptyLevel,
  OrbKind (..),
  Orb (..),
  Level (..),
  Difficulty (..),
  difficultyName,
) where

import Data.Char (isUpper)
import Data.Ix (Ix)
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Math

-- | The two kinds of surface. Only what you stand on matters.
data Material
  = -- | Standing on it outside a checkpoint circle sends you back to the last checkpoint.
    Ground
  | -- | Safe, but air physics: no friction, no jump or crouch. Stores a bhop.
    Slippery
  deriving stock (Show, Eq, Ord, Bounded, Ix)

data Solid = Solid {material :: Material, poly :: Poly}

-- | A place where the crystal can be, and when it comes there.
data Crystal = Crystal {crystalPos :: Vec, crystalTurn :: Turn}

-- | A moment in a run. Later moments compare greater.
data Turn = Turn
  { turnCheckpoint :: Int
  -- ^ The last checkpoint reached.
  , turnOrbs :: Int
  -- ^ Refresh orbs picked up since.
  }
  deriving stock (Show, Eq, Ord)

data Checkpoint = Checkpoint
  { cpCentre :: Vec
  , cpRadius :: Double
  , cpGa :: GaLimit
  -- ^ For the section to the next checkpoint.
  , cpHint :: String
  }

data GaLimit = Uses Int | Unlimited
  deriving stock (Show, Eq)

addUses :: Int -> GaLimit -> GaLimit
addUses k = \case
  Uses n -> Uses (n + k)
  Unlimited -> Unlimited

-- | The shape of the GA flight (6.1). Part of the level so the tuning panel can change it live.
data GaCurve = GaCurve {gcSpeed :: Double, gcAccel :: Double, gcEase :: Double, gcRelease :: Double}
  deriving stock (Show, Read, Eq)

defaultGaCurve :: GaCurve
defaultGaCurve = GaCurve gaSpeed gaAccel gaEase gaRelease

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
  , orbSection :: Int
  -- ^ The checkpoint that the section it is in starts at.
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

-- | One with nothing in it.
emptyLevel :: Level
emptyLevel =
  Level
    { levelName = ""
    , description = ""
    , difficulty = Nothing
    , solids = []
    , crystals = []
    , checkpoints = []
    , orbs = []
    , killZones = []
    , gaCurve = defaultGaCurve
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
  deriving stock (Show, Eq, Ord, Bounded, Ix)

-- | In words, like "Low Intermediate".
difficultyName :: Difficulty -> String
difficultyName = drop 1 . concatMap (\c -> [' ' | isUpper c] <> [c]) . show
