-- | Levels: a list of solid records plus trigger records (AGENTS.md section 10).
-- The renderer and the physics are both generated from this one list.
module Mparkour.Level (
  Material (..),
  Solid (..),
  solid,
  Crystal (..),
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

-- | The two kinds of surface in Mercy parkour. Only what you stand on
-- matters: touching any wall from the side is safe.
data Material
  = -- | The floor, and most obstacles (walls, pillars, roofs). Standing on it
    --     anywhere outside a checkpoint circle sends you back to the last
    --     checkpoint. Inside a circle it is ordinary ground, with friction.
    Ground
  | -- | Holds you up but is not ground: it never sends you back, but you stay
    --     in the air state on it. Nothing stops you (no friction), so any sideways
    --     speed carries you off, and you can't jump or crouch from it. Touching it
    --     stores a bhop, like any safe surface (Bhop Reset).
    Slippery
  deriving stock (Show, Eq, Enum, Bounded)

-- | One solid: the record, and the polyhedron built from it once.
data Solid = Solid
  { shape :: Shape
  , material :: Material
  , poly :: Poly
  }

solid :: Material -> Shape -> Solid
solid m s = Solid{shape = s, material = m, poly = shapePoly s}

-- | A GA target, floating at its position. Crystals have no collision: GA stops
-- short of them, and they never block a line of sight.
newtype Crystal = Crystal {crystalPos :: Vec}

-- | The crystal as drawn: a diamond centred on its position.
crystalShape :: Crystal -> Shape
crystalShape b = Diamond b.crystalPos 0.45 0.75

-- | A flat circle on the ground. Standing in it is safe; standing in the next
-- one (with its required orbs) reaches it.
data Checkpoint = Checkpoint
  { cpCentre :: Vec
  -- ^ The centre of the circle, on the ground. Also where you respawn.
  , cpRadius :: Double
  , cpGa :: GaLimit
  -- ^ How many GAs the section from this checkpoint to the next allows.
  , cpHint :: String
  -- ^ The intended techs, shown as a hint.
  }

-- | GA uses per section. Most sections allow one; refresh orbs give a use back
-- (and reset the cooldown).
data GaLimit = Uses Int | Unlimited
  deriving stock (Show, Eq)

-- | Gives uses back (or takes them, with a negative count).
addUses :: Int -> GaLimit -> GaLimit
addUses k = \case
  Uses n -> Uses (n + k)
  Unlimited -> Unlimited

-- | The shape of the GA flight (6.1). Part of the level, not 'Mparkour.Config',
-- so the game's tuning panel can change it live; a replay needs the same values.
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

-- | A level: its solids and triggers.
data Level = Level
  { levelName :: String
  , solids :: [Solid]
  , crystals :: [Crystal]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  , gaCurve :: GaCurve
  }
