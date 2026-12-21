-- | Levels: a list of solid records plus trigger records (AGENTS.md section 10).
-- The renderer and the physics are both generated from this one list.
module Mparkour.Level (
  Material (..),
  Solid (..),
  solid,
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
  crystalShape,
) where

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
  { shape :: Shape
  , material :: Material
  , poly :: Poly
  }

solid :: Material -> Shape -> Solid
solid m s = Solid{shape = s, material = m, poly = shapePoly s}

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

crystalShape :: Vec -> Shape
crystalShape centre = Diamond centre 0.45 0.75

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
  , gcEndWindow :: Double
  -- ^ Distance from the crystal where the end window starts (m).
  , gcEndBlend :: Double
  -- ^ How far the direction blends toward the camera at the end (0-1).
  , gcEase :: Double
  -- ^ Ease-out: the speed is at most this times the distance left (1/s).
  , gcRelease :: Double
  -- ^ Below this eased speed GA stops pulling and the player falls (m/s).
  }
  deriving stock (Show, Read, Eq)

defaultGaCurve :: GaCurve
defaultGaCurve =
  GaCurve
    { gcSpeed = gaSpeed
    , gcAccel = gaAccel
    , gcEndWindow = endWindowDistance
    , gcEndBlend = endWindowMaxBlend
    , gcEase = gaEase
    , gcRelease = gaRelease
    }

data OrbKind
  = -- | Resets the GA cooldown.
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
  , solids :: [Solid]
  , crystals :: [Crystal]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  , gaCurve :: GaCurve
  }
