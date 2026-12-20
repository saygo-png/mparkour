{- | Levels: a list of solid records plus trigger records (AGENTS.md section 10).
The renderer and the physics are both generated from this one list.
-}
module Mparkour.Level (
  Material (..),
  Solid (..),
  solid,
  Bot (..),
  Checkpoint (..),
  OrbKind (..),
  Orb (..),
  Level (..),
  LevelSpec (..),
  mkLevel,
  botShape,
) where

import Mparkour.Geometry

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
newtype Bot = Bot {botPos :: V3}

-- | The bot's body as drawn: a diamond centred on its position.
botShape :: Bot -> Shape
botShape b = Diamond b.botPos 0.45 0.75

{- | A flat circle on the ground. Standing in it is safe; standing in the next
one (with its required orbs) reaches it.
-}
data Checkpoint = Checkpoint
  { cpCentre :: V3
  -- ^ The centre of the circle, on the ground. Also where you respawn.
  , cpRadius :: Double
  , cpHint :: String
  -- ^ The intended techs, shown as a hint.
  }

data OrbKind
  = -- | Resets the GA cooldown.
    Refresh
  | -- | Must be collected before checkpoint n counts.
    RequiredFor Int
  deriving stock (Show, Eq)

data Orb = Orb
  { orbCentre :: V3
  , orbRadius :: Double
  , orbKind :: OrbKind
  }

-- | A level as authored.
data LevelSpec = LevelSpec
  { specName :: String
  , specSolids :: [(Material, Shape)]
  , specBots :: [V3]
  , specCheckpoints :: [Checkpoint]
  , specOrbs :: [Orb]
  , specKillZones :: [Shape]
  }

-- | A level ready to play.
data Level = Level
  { levelName :: String
  , solids :: [Solid]
  , bots :: [Bot]
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  }

mkLevel :: LevelSpec -> Level
mkLevel s =
  Level
    { levelName = s.specName
    , solids = map (uncurry solid) s.specSolids
    , bots = map Bot s.specBots
    , checkpoints = s.specCheckpoints
    , orbs = s.specOrbs
    , killZones = map (solid Stone) s.specKillZones
    }
