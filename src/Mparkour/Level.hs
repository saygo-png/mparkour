-- | What a level is made of (AGENTS.md section 10).
module Mparkour.Level (module Mparkour.Level, module Mparkour.Geometry) where

import Data.Text qualified as T
import Mparkour.Geometry
import Mparkour.Prelude

-- | The two kinds of surface. Only what you stand on matters.
data Material
  = -- | Standing on it outside a checkpoint circle sends you back to the last checkpoint.
    Ground
  | -- | Safe, but air physics: no friction, no jump, crouch or bhop.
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
  , cpHint :: Text
  }

data GaLimit = Uses Int | Unlimited
  deriving stock (Show, Read, Eq)

addUses :: Int -> GaLimit -> GaLimit
addUses k = \case
  Uses n -> Uses (n + k)
  Unlimited -> Unlimited

data OrbKind
  = -- | Gives a GA back, which still waits for the cooldown.
    Refresh
  | -- | Must be collected before checkpoint n counts.
    RequiredFor Int
  deriving stock (Show, Eq, Ord)

data Orb = Orb
  { orbCentre :: Vec
  , orbRadius :: Double
  , orbKind :: OrbKind
  , orbSection :: Int
  -- ^ The checkpoint that the section it is in starts at.
  }

data Level = Level
  { levelName :: Text
  , description :: Text
  , difficulty :: Maybe Difficulty
  , solids :: [Solid]
  , crystals :: [Crystal]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Poly]
  , abyss :: Double
  -- ^ Feet below this height return the player.
  }

-- | One with nothing in it.
emptyLevel :: Level
emptyLevel = Level{levelName = "", description = "", difficulty = Nothing, solids = [], crystals = [], checkpoints = [], orbs = [], killZones = [], abyss = -fallDepth}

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
difficultyName :: Difficulty -> Text
difficultyName = T.drop 1 . T.concatMap (\c -> memptyIfFalse (isUpper c) " " <> one c) . show
