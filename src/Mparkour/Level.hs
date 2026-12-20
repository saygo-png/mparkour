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
  = -- | Safe to touch and stand on.
    Stone
  | -- | Checkpoint platforms; safe, drawn differently.
    Pad
  | -- | Touching it sends you back to the last checkpoint.
    Lava
  | -- | Bots (GA targets); safe to touch.
    BotSkin
  deriving stock (Show, Eq, Enum, Bounded)

-- | One solid: the record, and the polyhedron built from it once.
data Solid = Solid
  { shape :: Shape
  , material :: Material
  , poly :: Poly
  }

solid :: Material -> Shape -> Solid
solid m s = Solid{shape = s, material = m, poly = shapePoly s}

-- | A GA target, standing at its position.
newtype Bot = Bot {botPos :: V3}

-- | The bot's body: a diamond centred on its position.
botShape :: Bot -> Shape
botShape b = Diamond b.botPos 0.45 0.75

data Checkpoint = Checkpoint
  { cpCentre :: V3
  , cpRadius :: Double
  , cpSpawn :: V3
  -- ^ Where the player's feet go on respawn.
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

{- | A level ready to play: its solids include the bots' bodies, which come
after the authored solids, so bot @i@ is solid @botSolid0 + i@.
-}
data Level = Level
  { levelName :: String
  , solids :: [Solid]
  , bots :: [Bot]
  , botSolid0 :: Int
  , checkpoints :: [Checkpoint]
  , orbs :: [Orb]
  , killZones :: [Solid]
  }

mkLevel :: LevelSpec -> Level
mkLevel s =
  Level
    { levelName = s.specName
    , solids = map (uncurry solid) s.specSolids ++ map (solid BotSkin . botShape) botList
    , bots = botList
    , botSolid0 = length s.specSolids
    , checkpoints = s.specCheckpoints
    , orbs = s.specOrbs
    , killZones = map (solid Lava) s.specKillZones
    }
  where
    botList = map Bot s.specBots
