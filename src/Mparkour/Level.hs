{- | Levels: a list of solid records plus trigger records (AGENTS.md section 10).
The renderer and the physics are both generated from this one list.
-}
module Mparkour.Level (
  Material (..),
  Solid (..),
  solid,
  Bot (..),
  Checkpoint (..),
  GaLimit (..),
  addUses,
  GaCurve (..),
  defaultGaCurve,
  OrbKind (..),
  Orb (..),
  Level (..),
  botShape,
) where

import Mparkour.Config (GaCurve (..), defaultGaCurve)
import Mparkour.Geometry
import Mparkour.Math

data Material
  = -- | Obstacles: walls, pillars, roofs. Safe to touch and stand on.
    Stone
  | {- | The floor. Standing on it anywhere outside a checkpoint circle sends
    you back to the last checkpoint.
    -}
    Ground
  deriving stock (Show, Eq, Enum, Bounded)

-- | One solid: the record, and the polyhedron built from it once.
data Solid = Solid
  { shape :: Shape
  , material :: Material
  , poly :: Poly
  }

solid :: Material -> Shape -> Solid
solid m s = Solid{shape = s, material = m, poly = shapePoly s}

{- | A GA target, floating at its position. Bots have no collision: GA stops
short of them, and they never block a line of sight.
-}
newtype Bot = Bot {botPos :: Vec}

-- | The bot's body as drawn: a diamond centred on its position.
botShape :: Bot -> Shape
botShape b = Diamond b.botPos 0.45 0.75

{- | A flat circle on the ground. Standing in it is safe; standing in the next
one (with its required orbs) reaches it.
-}
data Checkpoint = Checkpoint
  { cpCentre :: Vec
  -- ^ The centre of the circle, on the ground. Also where you respawn.
  , cpRadius :: Double
  , cpGa :: GaLimit
  -- ^ How many GAs the section from this checkpoint to the next allows.
  , cpHint :: String
  -- ^ The intended techs, shown as a hint.
  }

{- | GA uses per section. Most sections allow one; refresh orbs give a use back
(and reset the cooldown).
-}
data GaLimit = Uses Int | Unlimited
  deriving stock (Show, Eq)

-- | Gives uses back (or takes them, with a negative count).
addUses :: Int -> GaLimit -> GaLimit
addUses k = \case
  Uses n -> Uses (n + k)
  Unlimited -> Unlimited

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
  , bots :: [Bot]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  , gaCurve :: GaCurve
  }
