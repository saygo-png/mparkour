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
  AirMode (..),
  AirControl (..),
  defaultAirControl,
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

-- | How the movement keys steer in the air.
data AirMode
  = -- | Push the velocity toward the wished one at 'acAccel' (measured from
    -- Overwatch): under the air speed it never passes it, above it the keys
    -- only turn the velocity, so fast flights turn slowly.
    Accelerate
  | -- | Turn the velocity toward the wished direction at a fixed angle per
    -- second ('acTurnRate'), at any speed. Fast flights turn as quickly as slow ones.
    Rotate
  | -- | 'Accelerate', but never turning slower than 'acTurnRate': snappy at low
    -- speed like 'Rotate', heavier at high speed like the measurements.
    Hybrid
  deriving stock (Show, Read, Eq, Enum, Bounded)

-- | The air control tuning. Part of the level for the same reason as 'GaCurve'.
data AirControl = AirControl
  { acMode :: AirMode
  , acAccel :: Double
  -- ^ Sideways acceleration of the velocity (m/s²).
  , acMaxSpeed :: Double
  -- ^ The air speed the keys build up to (m/s).
  , acDrain :: Double
  -- ^ Rate (1/s) at which a faster flight drains back to 'acMaxSpeed'.
  , acTurnRate :: Double
  -- ^ Turn rate for 'Rotate' and the floor for 'Hybrid' (degrees/s).
  }
  deriving stock (Show, Read, Eq)

defaultAirControl :: AirControl
defaultAirControl =
  AirControl
    { acMode = Accelerate
    , acAccel = airAccel
    , acMaxSpeed = airMaxSpeed
    , acDrain = airDrain
    , acTurnRate = 180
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
  , airControl :: AirControl
  }
