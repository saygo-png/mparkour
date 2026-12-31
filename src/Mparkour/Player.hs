-- | A player: what they do, how they are, and what they can reach (AGENTS.md sections 5, 6 and 12).
module Mparkour.Player where

import Data.Set qualified as Set
import Mparkour.Level
import Mparkour.Prelude

-- * Input

data Action = Forward | Back | StrafeLeft | StrafeRight | Jump | Crouch | GA | Beam
  deriving stock (Show, Read, Eq, Ord, Bounded, Ix)

data EventKind
  = Press Action
  | Release Action
  | -- | Releases GA, but a launch keeps its speed as if it was held: for toggling GA.
    LetGoGa
  | Look
  | Respawn
  | -- | Goes on by so many checkpoints, or back.
    Skip Int
  deriving stock (Show, Read, Eq)

-- | A timestamped input command, carrying the look direction at its time.
data Event = Event
  { evTime :: Double
  -- ^ Milliseconds since the run started.
  , evYaw :: Double
  -- ^ Radians; 0 looks along -z, positive turns left.
  , evPitch :: Double
  -- ^ Radians; positive looks up.
  , evKind :: EventKind
  }
  deriving stock (Show, Read, Eq)

-- * State

-- | An active GA.
data Ga = Ga
  { gaGoal :: Vec
  -- ^ Where the crystal was when GA started, even if the crystal moves on.
  , gaStop :: Vec
  -- ^ Where GA flies: a little short of the goal (6.1).
  , gaTime :: Double
  , gaUnseen :: Double
  , gaPull :: Double
  -- ^ The eased flight speed. 0 before GA starts to pull and after it has arrived.
  , gaCoast :: Double
  -- ^ How long GA no longer pulls: its end window (6.1). 0 while it pulls.
  , gaDir :: Vec
  , gaVel :: Vec
  -- ^ Starts from the player's velocity and turns to 'gaDir' while GA pulls; collisions
  --   don't change it, so a blocked GA keeps pushing (6.1).
  , gaCarry :: Double
  -- ^ How fast the body was sinking or rising when GA started. It keeps moving that way
  --   while GA pulls (5.1).
  , gaTall :: Double
  -- ^ The height as GA started. Below it, crouching pulls the feet up. [measured]
  }
  deriving stock (Show, Read, Eq)

pulling :: Ga -> Bool
pulling g = g.gaCoast <= 0

data PlayerState = PlayerState
  { pos :: Vec
  -- ^ The bottom of the capsule.
  , vel :: Vec
  , yaw :: Double
  , pitch :: Double
  , held :: Set Action
  , grounded :: Bool
  , slipping :: Bool
  -- ^ On a slippery surface: air physics, but safe.
  , stillFor :: Double
  -- ^ How long the player has been standing still on a slippery surface (s).
  , crouched :: Bool
  , height :: Double
  , heightVel :: Double
  , ga :: Maybe Ga
  , cooldown :: Double
  -- ^ Time until the next GA (s). It stands still while GA is active and during a boost.
  , boost :: Double
  -- ^ Time left of the boost after a launch (s).
  , boostKept :: Bool
  -- ^ No air drain during the boost, as GA wasn't released (6.3).
  , cancelled :: Maybe (Double, Double)
  -- ^ The charge of a GA that was just let go, and how long it still launches (6.3).
  , bhopStored :: Bool
  , tapping :: Bool
  -- ^ In the first tick of a slingshot off the ground, which brings the bhop back if jump is let go now (5.2).
  , beam :: Maybe (Vec, Double)
  -- ^ The beamed crystal, and how long it has been out of sight or range.
  , gaLeft :: GaLimit
  , checkpoint :: Int
  , collected :: Set Int
  , ticks :: Int
  , finishedAt :: Maybe Int
  , deaths :: Int
  , orbNotice :: Maybe OrbNotice
  , skippedFrom :: Maybe (Int, Int)
  -- ^ The checkpoint and the deaths when they skipped. The run stands still until they are back at that checkpoint.
  }
  deriving stock (Show, Read, Eq)

-- | Landed in the next checkpoint with too few orbs.
data OrbNotice = OrbNotice {orbsHave :: Int, orbsNeed :: Int, noticeLeft :: Double}
  deriving stock (Show, Read, Eq)

-- * Queries

-- | The point GA steers by. It ignores crouching, so a GA from a settled crouch
-- flies like a plain one. [measured]
centre :: PlayerState -> Vec
centre p = p.pos + V3 0 (standHeight / 2) 0

eyePos :: PlayerState -> Vec
eyePos p = p.pos + V3 0 (p.height - eyeBelowTop) 0

lookDir :: PlayerState -> Vec
lookDir p = dirOf p.yaw p.pitch

-- | How full the charge is (0 to 1) after some time in GA (6.2).
chargeOf :: Double -> Double
chargeOf time = clamp01 ((time - chargeDelay) / chargeTime)

-- | The horizontal direction the movement keys ask for (zero if none).
wishDir :: PlayerState -> Vec
wishDir p = normOr 0 ((key Forward - (1 - backpedalSlowdown) * key Back) *^ dirOf p.yaw 0 + (key StrafeRight - key StrafeLeft) *^ right)
  where
    key a = if Set.member a p.held then 1 else 0
    right = V3 (cos p.yaw) 0 (-(sin p.yaw))

-- | The crystals the player can use: the one at the latest place whose turn has
-- come, or in free mode all of them.
activeCrystals :: Level -> PlayerState -> [Vec]
activeCrystals level p
  | isJust p.finishedAt = map (.crystalPos) level.crystals
  | otherwise = map (.crystalPos) . take 1 $ sortOn (Down . (.crystalTurn)) [c | c <- level.crystals, c.crystalTurn <= now]
  where
    now = Turn p.checkpoint (length (Set.intersection (orbsWhere (== Refresh) level) p.collected))

-- | Whether the player can pick up an orb: one of the section they are in, or in free mode any.
orbActive :: PlayerState -> Orb -> Bool
orbActive p o = isJust p.finishedAt || o.orbSection == p.checkpoint

-- | The orbs of some kinds, by their places in the level's list.
orbsWhere :: (OrbKind -> Bool) -> Level -> Set Int
orbsWhere wanted level = Set.fromDistinctAscList [i | (i, o) <- zip [0 ..] level.orbs, wanted o.orbKind]

lineOfSight :: Level -> Vec -> Vec -> Bool
lineOfSight level from to = not (any (segmentHitsPoly from to . (.poly)) level.solids)

-- | The active crystal nearest the crosshair in the facing cone, in range and in sight.
facingTarget :: Level -> PlayerState -> Double -> Maybe Vec
facingTarget level p range =
  fmap snd . listToMaybe . sortWith (Down . fst) $
    [ (dot (lookDir p) (normOr 0 (crystal - eye)), crystal)
    | crystal <- activeCrystals level p
    , inRange p range crystal
    , any (faced . subtract eye) (targetBody crystal)
    , lineOfSight level eye crystal
    ]
  where
    eye = eyePos p
    faced d = acos (min 1 (dot (lookDir p) (normOr 0 d))) <= facingAngle + asin (min 1 (playerRadius / norm d))

-- | The balls that a target's body is made of.
targetBody :: Vec -> [Vec]
targetBody crystal = [crystal + V3 0 y 0 | y <- bodyHeights]

-- | Whether a target's body is this close to the eyes.
inRange :: PlayerState -> Double -> Vec -> Bool
inRange p range = any ((<= range + playerRadius) . norm . subtract (eyePos p)) . targetBody

-- | Where GA would fly now: the faced crystal, or else the beamed one, which
-- needs no line of sight (6.4).
gaTarget :: Level -> PlayerState -> Maybe Vec
gaTarget level p = mfilter ((> gaMinRange) . norm . subtract (centre p)) (facingTarget level p gaRange <|> mfilter (inRange p gaRange) (fst <$> p.beam))

canGa :: Level -> PlayerState -> Bool
canGa level p = isNothing p.ga && ready p && isJust (gaTarget level p)

ready :: PlayerState -> Bool
ready p = p.cooldown <= 0 && hasUse p

hasUse :: PlayerState -> Bool
hasUse p = case p.gaLeft of
  Uses n -> n > 0
  Unlimited -> True

runSeconds :: PlayerState -> Double
runSeconds p = fromIntegral (fromMaybe p.ticks p.finishedAt) / simRate
