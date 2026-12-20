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
  GaCurve (..),
  defaultGaCurve,
  OrbKind (..),
  Orb (..),
  Level (..),
  LevelSpec (..),
  mkLevel,
  botShape,
) where

import Mparkour.Config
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

{- | The shape of the GA flight (6.1). Part of the level, not 'Mparkour.Config',
so the game's tuning panel can change it live; a replay needs the same values.
-}
data GaCurve = GaCurve
  { gcSpeed :: Double
  -- ^ Flight speed (m/s).
  , gcAccel :: Double
  -- ^ How fast the velocity turns toward the flight direction (m/s²).
  , gcEndWindow :: Double
  -- ^ Distance from the bot where the end window starts (m).
  , gcEndBlend :: Double
  -- ^ How far the direction blends toward the camera at the end (0-1).
  , gcDip :: Double
  -- ^ How far below the bot the aim sinks by the end (m).
  , gcArrive :: Double
  -- ^ Distance from the bot's centre where GA arrives and starts braking (m).
  , gcStopAccel :: Double
  -- ^ Braking after arrival (m/s²).
  }
  deriving stock (Show, Read, Eq)

defaultGaCurve :: GaCurve
defaultGaCurve =
  GaCurve
    { gcSpeed = gaSpeed
    , gcAccel = gaAccel
    , gcEndWindow = endWindowDistance
    , gcEndBlend = endWindowMaxBlend
    , gcDip = gaDip
    , gcArrive = gaArriveDistance
    , gcStopAccel = gaStopAccel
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
  , gaCurve :: GaCurve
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
    , gaCurve = defaultGaCurve
    }
