-- | The movement rules, as a pure fixed-tick step (AGENTS.md sections 4-6 and 12).
module Mparkour.Sim (
  -- * Input
  Action (..),
  EventKind (..),
  Event (..),

  -- * State
  Ga (..),
  PlayerState (..),
  OrbNotice (..),
  GameState (..),
  newPlayer,
  newGame,

  -- * Stepping
  step,
  tickPlayer,
  runLog,

  -- * Queries (for the camera, HUD and tests)
  eyePos,
  lookDir,
  centre,
  activeCrystals,
  gaTarget,
  canGa,
  hasUse,
  bhopped,
  runSeconds,
) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.List (sortOn, (!?))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math

-- * Input

data Action = Forward | Back | StrafeLeft | StrafeRight | Jump | Crouch | GA | Beam
  deriving stock (Show, Read, Eq, Ord)

data EventKind = Press Action | Release Action | Look | Respawn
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
  , gaLeftover :: Double
  -- ^ Distance left to 'gaStop'.
  , gaTime :: Double
  , gaCharge :: Double
  , gaUnseen :: Double
  -- ^ How long the latched target has been out of sight.
  , gaPull :: Double
  -- ^ The eased flight speed this tick.
  , gaCoast :: Bool
  -- ^ GA no longer pulls (the dip); it ends on landing.
  , gaDir :: Vec
  -- ^ The current flight direction.
  , gaVel :: Vec
  -- ^ Starts from the player's velocity and blends toward 'gaDir'; collisions
  --   don't change it, so a blocked GA keeps pushing (6.1).
  , gaCarry :: Double
  -- ^ How fast the body was sinking or rising when GA started ('heightVel').
  --   It keeps moving that way while GA pulls (5.1).
  }
  deriving stock (Show, Eq)

-- | Everything about one player that changes during a run.
data PlayerState = PlayerState
  { pos :: Vec
  -- ^ The bottom of the capsule.
  , vel :: Vec
  , yaw :: Double
  , pitch :: Double
  , held :: Set Action
  , grounded :: Bool
  -- ^ Standing on ground: ground movement, friction, jumping.
  , slipping :: Bool
  -- ^ On a slippery surface: air physics, but safe, and it stores a bhop.
  , crouched :: Bool
  , height :: Double
  -- ^ The capsule height, easing between standing and crouched.
  , heightVel :: Double
  -- ^ How fast 'height' changed this tick (m/s).
  , ga :: Maybe Ga
  , cooldown :: Double
  , launchHeld :: Bool
  -- ^ Still holding GA since the launch: no air drain until release or landing.
  , bhopStored :: Bool
  -- ^ One stored landing jump (5.2): stored on safe ground, used by a jump.
  , beam :: Maybe (Vec, Double)
  -- ^ The beamed crystal, and how long it has been out of sight or range. The
  --   beam stays attached when the crystal moves.
  , gaArmed :: Bool
  -- ^ GA pressed but not started: it starts once a target and cooldown allow.
  , gaLeft :: GaLimit
  -- ^ GA uses left in this section.
  , checkpoint :: Int
  , collected :: Set Int
  , ticks :: Int
  -- ^ The run timer, in ticks.
  , finishedAt :: Maybe Int
  , deaths :: Int
  , orbNotice :: Maybe OrbNotice
  -- ^ Shown after landing in the next checkpoint without its required orbs.
  }
  deriving stock (Show, Eq)

-- | Landed in the next checkpoint with too few orbs.
data OrbNotice = OrbNotice
  { orbsHave :: Int
  , orbsNeed :: Int
  , noticeLeft :: Double
  }
  deriving stock (Show, Eq)

data GameState = GameState
  { tick :: Int
  , players :: [PlayerState]
  }
  deriving stock (Show, Eq)

newPlayer :: Level -> PlayerState
newPlayer level =
  respawn
    level
    PlayerState
      { pos = 0
      , vel = 0
      , yaw = 0
      , pitch = 0
      , held = Set.empty
      , grounded = False
      , slipping = False
      , crouched = False
      , height = standHeight
      , heightVel = 0
      , ga = Nothing
      , cooldown = 0
      , launchHeld = False
      , bhopStored = False
      , beam = Nothing
      , gaArmed = False
      , gaLeft = Unlimited
      , checkpoint = 0
      , collected = Set.empty
      , ticks = 0
      , finishedAt = Nothing
      , deaths = 0
      , orbNotice = Nothing
      }

-- | A new game with a number of players.
newGame :: Level -> Int -> GameState
newGame level n = GameState{tick = 0, players = replicate n (newPlayer level)}

-- | Back to the current checkpoint, with GA state and cooldown reset. Before
-- the first checkpoint this also restarts the timer.
respawn :: Level -> PlayerState -> PlayerState
respawn level p = case level.checkpoints !? p.checkpoint of
  Nothing -> p
  Just cp ->
    p
      { pos = cp.cpCentre
      , vel = 0
      , grounded = False
      , slipping = False
      , crouched = False
      , height = standHeight
      , heightVel = 0
      , ga = Nothing
      , cooldown = 0
      , launchHeld = False
      , bhopStored = False
      , beam = Nothing
      , gaArmed = False
      , gaLeft = if isJust p.finishedAt then Unlimited else cp.cpGa
      , collected = Set.empty
      , ticks = if p.checkpoint == 0 && isNothing p.finishedAt then 0 else p.ticks
      }

-- * Queries

capsuleAt :: Double -> Vec -> Capsule
capsuleAt h feet = Capsule (feet + V3 0 playerRadius 0) (feet + V3 0 (h - playerRadius) 0) playerRadius

capsule :: PlayerState -> Capsule
capsule p = capsuleAt p.height p.pos

-- | The point GA steers by. It ignores crouching, so a GA from a settled crouch
-- flies like a plain one. [measured]
centre :: PlayerState -> Vec
centre p = p.pos + V3 0 (standHeight / 2) 0

eyePos :: PlayerState -> Vec
eyePos p = p.pos + V3 0 (p.height - eyeBelowTop) 0

lookDir :: PlayerState -> Vec
lookDir p = dirOf p.yaw p.pitch

-- | The look direction lifted by 'slingLift', capped at straight up.
slingDir :: PlayerState -> Vec
slingDir p = dirOf p.yaw (min (pi / 2) (p.pitch + slingLift))

dirOf :: Double -> Double -> Vec
dirOf yaw pitch = V3 (-(sin yaw * cos pitch)) (sin pitch) (-(cos yaw * cos pitch))

-- | Straight ahead along the ground.
forwardDir :: PlayerState -> Vec
forwardDir p = V3 (-(sin p.yaw)) 0 (-(cos p.yaw))

-- | The horizontal direction the movement keys ask for (zero if none).
wishDir :: PlayerState -> Vec
wishDir p = normOr 0 (axis Forward Back *^ forwardDir p + axis StrafeRight StrafeLeft *^ right)
  where
    axis a b = (if Set.member a p.held then 1 else 0) - (if Set.member b p.held then 1 else 0)
    right = V3 (cos p.yaw) 0 (-(sin p.yaw))

-- | The crystals the player can use: the one at the latest place whose turn has
-- come, or in free mode all of them.
activeCrystals :: Level -> PlayerState -> [Vec]
activeCrystals level p
  | isJust p.finishedAt = map (.crystalPos) level.crystals
  | otherwise = map (.crystalPos) . take 1 $ sortOn (Down . (.crystalTurn)) [c | c <- level.crystals, c.crystalTurn <= now]
  where
    now = Turn p.checkpoint (length [() | (i, o) <- zip [0 ..] level.orbs, o.orbKind == Refresh, Set.member i p.collected])

-- | Nothing solid between two points.
lineOfSight :: Level -> Vec -> Vec -> Bool
lineOfSight level from to = not (any (segmentHitsPoly from to . (.poly)) level.solids)

-- | The active crystal nearest the crosshair in the facing cone, in range and in sight.
facingTarget :: Level -> PlayerState -> Double -> Maybe Vec
facingTarget level p range =
  fmap snd . listToMaybe . sortOn (Down . fst) $
    [ (c, crystal)
    | crystal <- activeCrystals level p
    , let d = crystal - eye
          dist = norm d
          c = dot (lookDir p) d / dist
    , dist <= range
    , dist > 1e-6
    , c >= facingCosine
    , lineOfSight level eye crystal
    ]
  where
    eye = eyePos p

-- | Where GA would fly now: the faced crystal, or else the beamed one, which
-- needs no line of sight (6.4).
gaTarget :: Level -> PlayerState -> Maybe Vec
gaTarget level p = facingTarget level p gaRange <|> mfilter inRange (fst <$> p.beam)
  where
    inRange crystal = norm (crystal - eyePos p) <= gaRange

canGa :: Level -> PlayerState -> Bool
canGa level p = isNothing p.ga && p.cooldown <= 0 && hasUse p && isJust (gaTarget level p)

hasUse :: PlayerState -> Bool
hasUse p = case p.gaLeft of
  Uses n -> n > 0
  Unlimited -> True

runSeconds :: PlayerState -> Double
runSeconds p = fromIntegral (fromMaybe p.ticks p.finishedAt) / simRate

-- * Stepping

-- | One tick for every player. Each player gets the events that fall inside
-- this tick, in timestamp order.
step :: Level -> [[Event]] -> GameState -> GameState
step level inputs g =
  GameState{tick = g.tick + 1, players = zipWith (tickPlayer level) (inputs ++ repeat []) g.players}

-- | The state after each of @n@ ticks of an input log.
runLog :: Level -> PlayerState -> [Event] -> Int -> [PlayerState]
runLog level p0 events n = go 0 p0 events
  where
    go k p evs
      | k >= n = []
      | otherwise =
          let end = fromIntegral (k + 1) * tickMs
              (now, later) = span ((< end) . (.evTime)) evs
              p' = tickPlayer level now p
           in p' : go (k + 1) p' later

-- | The tick order of AGENTS.md section 5.
tickPlayer :: Level -> [Event] -> PlayerState -> PlayerState
tickPlayer level events p0 =
  let
    -- 1-2. Input events, then crouching.
    p1 = easeHeight level (foldl' (applyEvent level) p0 events)
    -- 3. GA and the beam.
    p2 = updateGa level (updateBeam level p1)
    -- 4-5, 8. Acceleration, gravity, glide, friction.
    p3 = integrate level p2
    -- 6. Move and collide (and triggers, 9).
    (p4, died) = moveAndCollide level p3
    -- 7. Landing jump.
    p5 = landingJump p3 p4
   in
    timers (if died then respawn level p5{deaths = p5.deaths + 1} else p5)

applyEvent :: Level -> PlayerState -> Event -> PlayerState
applyEvent level p0 e = case e.evKind of
  Look -> p
  Respawn -> respawn level p
  Press a
    | Set.member a p.held -> p
    | otherwise -> press level a p{held = Set.insert a p.held}
  Release a
    | Set.member a p.held -> release a p{held = Set.delete a p.held}
    | otherwise -> p
  where
    p = p0{yaw = e.evYaw, pitch = e.evPitch}

launchCharge :: PlayerState -> Maybe Double
launchCharge p = case p.ga of
  Just g -> Just g.gaCharge
  Nothing -> Nothing

-- | Ends GA with a launch velocity.
launch :: Vec -> PlayerState -> PlayerState
launch v p =
  p
    { vel = v
    , ga = Nothing
    , cooldown = gaCooldown
    , launchHeld = Set.member GA p.held
    , grounded = False
    , slipping = False
    }

press :: Level -> Action -> PlayerState -> PlayerState
press level a p = case a of
  Jump
    -- Slingshot (6.3).
    | Just c <- launchCharge p -> launch (lerp slingMin slingMax c *^ slingDir p) p
    | p.grounded -> p{vel = withY jumpVelocity (horizontal p.vel), grounded = False, bhopStored = False}
    -- In the air, jump only glides (while held).
    | otherwise -> p
  Crouch
    -- Superjump (6.3): straight up.
    | Just c <- launchCharge p -> launch (lerp superjumpMin superjumpMax c *^ up) p
    -- Otherwise 'easeHeight' reads it from 'held'.
    | otherwise -> p
  GA -> p{gaArmed = isNothing p.ga}
  Beam -> p{beam = (,0) <$> facingTarget level p beamRange}
  Forward -> p
  Back -> p
  StrafeLeft -> p
  StrafeRight -> p

release :: Action -> PlayerState -> PlayerState
release a p = case a of
  GA
    | Just _ <- p.ga -> cancelGa p{gaArmed = False}
    | p.launchHeld -> p{launchHeld = False, gaArmed = False}
    | otherwise -> p{gaArmed = False}
  Crouch -> p
  Forward -> p
  Back -> p
  StrafeLeft -> p
  StrafeRight -> p
  Jump -> p
  Beam -> p

-- | Cancel GA (6.3): the player keeps their velocity.
cancelGa :: PlayerState -> PlayerState
cancelGa p = p{ga = Nothing, cooldown = gaCooldown}

-- | Crouches while the key is held on the ground, stands up if there is room,
-- and eases the height (5.1). A pulling GA keeps the stance it started in.
easeHeight :: Level -> PlayerState -> PlayerState
easeHeight level p = p{crouched = crouching, height = next, heightVel = (next - p.height) / tickDt}
  where
    crouching
      | Just g <- p.ga, not g.gaCoast = p.crouched
      | otherwise = (p.grounded && Set.member Crouch p.held) || (p.crouched && not (fits standHeight))
    target = if crouching then crouchHeight else standHeight
    eased = target + (p.height - target) * exp (-(crouchEase * tickDt))
    next = if eased <= p.height || fits eased then eased else p.height
    fits h = not (any (isJust . capsuleContact (capsuleAt h p.pos) . (.poly)) level.solids)

updateBeam :: Level -> PlayerState -> PlayerState
updateBeam level p = case p.beam of
  Nothing -> p
  Just (was, lost)
    | norm (crystal - eyePos p) <= beamRange && lineOfSight level (eyePos p) crystal -> p{beam = Just (crystal, 0)}
    | lost + tickDt > sightGrace -> p{beam = Nothing}
    | otherwise -> p{beam = Just (crystal, lost + tickDt)}
    where
      -- The beam moves with the crystal. In free mode nothing moves.
      crystal = if isJust p.finishedAt then was else fromMaybe was (listToMaybe (activeCrystals level p))

updateGa :: Level -> PlayerState -> PlayerState
updateGa level p = case p.ga of
  Nothing
    | p.gaArmed && p.cooldown <= 0 && hasUse p
    , Just crystal <- gaTarget level p ->
        updateGa level (startGa level.gaCurve crystal p)
    | otherwise -> p
  Just g -> fly level g p

endGa :: PlayerState -> PlayerState
endGa p = p{ga = Nothing, cooldown = gaCooldown}

fly :: Level -> Ga -> PlayerState -> PlayerState
fly level g p
  | unseen > sightGrace = endGa p
  | g.gaCoast && p.grounded = endGa p
  | otherwise =
      p
        { ga =
            Just
              g
                { gaTime = g.gaTime + tickDt
                , gaCharge = min 1 (g.gaCharge + chargeRate * tickDt)
                , gaUnseen = unseen
                , gaPull = pull
                , gaCoast = coast
                , gaDir = dir
                , gaLeftover = dist
                , gaCarry = if coast then 0 else g.gaCarry
                }
        }
  where
    c = level.gaCurve
    dist = norm (g.gaStop - centre p)
    unseen = if lineOfSight level (eyePos p) g.gaGoal then 0 else g.gaUnseen + tickDt
    pull = min c.gcSpeed (arriving + c.gcEase * dist)
    -- Climbing or diving into the stop is slower than flying level into it.
    arriving = gaSteepRelease + (c.gcRelease - gaSteepRelease) * norm (horizontal dir)
    dir = normOr g.gaDir (g.gaStop - centre p)
    -- There, or as close as it gets.
    coast = g.gaCoast || dist < gaArrival || (nearStop && g.gaLeftover - dist < gaStall * tickDt)
    nearStop = dist < c.gcRelease / c.gcEase && g.gaTime > gaSettle

-- | Latches GA onto the crystal and uses up a GA.
startGa :: GaCurve -> Vec -> PlayerState -> PlayerState
startGa c crystal p =
  p
    { ga =
        Just
          Ga
            { gaGoal = crystal
            , gaStop = crystal - min (norm toCrystal) (c.gcRelease / c.gcEase) *^ dir
            , gaLeftover = 1 / 0
            , gaTime = 0
            , gaCharge = 0
            , gaUnseen = 0
            , gaPull = 0
            , gaCoast = False
            , gaDir = dir
            , gaVel = p.vel
            , gaCarry = p.heightVel
            }
    , gaArmed = False
    , gaLeft = addUses (-1) p.gaLeft
    , launchHeld = False
    }
  where
    toCrystal = crystal - centre p
    dir = normOr (lookDir p) toCrystal

approach :: Vec -> Vec -> Double -> Vec
approach v target maxDelta
  | m <= maxDelta = target
  | otherwise = v + (maxDelta / m) *^ d
  where
    d = target - v
    m = norm d

integrate :: Level -> PlayerState -> PlayerState
integrate level p = case p.ga of
  Just g
    -- GA no longer pulls, so this is a fall like any other: the keys turn it (6.1).
    | g.gaCoast -> let v = air (wishDir p) in p{vel = v, ga = Just g{gaVel = v}}
    -- No steering while GA pulls.
    | otherwise ->
        let v = approach g.gaVel (g.gaPull *^ g.gaDir) (level.gaCurve.gcAccel * tickDt)
         in p{vel = v, ga = Just g{gaVel = v}}
  Nothing
    | p.grounded ->
        let h = horizontal p.vel
            speed = (if p.crouched then crouchSpeed else runSpeed) * backpedal
         in p{vel = withY (p.vel.y - gravity * tickDt) (approach h (speed *^ wishDir p) (groundAccel * tickDt))}
    | otherwise -> p{vel = air (wishDir p)}
  where
    -- Gravity, glide, air drain and Quake-style air control.
    air wish =
      let vy = p.vel.y
          fall = vy - gravity * tickDt
          glideVel = -glideFallSpeed
          vy'
            | Set.member Jump p.held && vy > glideVel = max fall (vy - glideEase * (vy - glideVel) * tickDt)
            | Set.member Jump p.held = vy + (glideVel - vy) * min 1 (glideEase * tickDt)
            | otherwise = fall
          h0 = horizontal p.vel
          s0 = norm h0
          h
            | p.launchHeld || s0 <= airMaxSpeed = h0
            | otherwise = ((airMaxSpeed + (s0 - airMaxSpeed) * (1 - airDrain * tickDt)) / s0) *^ h0
          -- Under the air speed the keys push toward the wish; above it they
          -- only turn, so faster flights turn slower.
          s = norm h
          turned = approach h (s *^ wish) (airAccel * tickDt)
          h'
            | wish == 0 = h
            | s > airMaxSpeed = if norm turned < 1e-6 then turned else (s / norm turned) *^ turned
            | otherwise = approach h (airMaxSpeed *^ wish) (airAccel * tickDt)
       in withY vy' h'
    backpedal = 1 - backpedalSlowdown * max 0 (-(dot (wishDir p) (forwardDir p)))

-- | Collide-and-slide in sub-steps, checking triggers at each. Returns whether the player died.
moveAndCollide :: Level -> PlayerState -> (PlayerState, Bool)
moveAndCollide level p0 = go n p0{grounded = False, slipping = False}
  where
    n = max 1 (ceiling (norm (motion p0) * tickDt / maxSubstep)) :: Int
    -- The body can move without that being velocity (5.1).
    motion p = p.vel + V3 0 (maybe 0 (.gaCarry) p.ga) 0
    go 0 p = (p, False)
    go k p =
      let moved = p{pos = p.pos + (tickDt / fromIntegral n) *^ motion p}
          (resolved, onGround) = resolve (4 :: Int) moved False
          (triggered, dead) = triggers level onGround resolved
       in if dead then (triggered, True) else go (k - 1) triggered
    resolve 0 p onGround = (p, onGround)
    resolve iters p onGround =
      let cap = capsule p
          contacts = [(d, nrm, s.material) | s <- level.solids, Just (d, nrm) <- [capsuleContact cap s.poly]]
       in case sortOn (\(d, _, _) -> Down d) contacts of
            [] -> (p, onGround)
            (d, nrm, mat) : _ ->
              let vn = dot p.vel nrm
                  walkable = nrm.y >= walkableNormalY
                  ground = walkable && mat == Ground
               in resolve
                    (iters - 1)
                    ( if ground
                        then
                          {- Push straight up: along a slanted edge normal you'd slide off. -}
                          p
                            { pos = p.pos + V3 0 ((d + 1e-5) / nrm.y) 0
                            , vel = if vn >= 0 then p.vel else withY (p.vel.y - vn / nrm.y) p.vel
                            , grounded = True
                            }
                        else
                          let v
                                | vn >= 0 = p.vel
                                | not walkable && -vn > bounceThreshold = p.vel - ((1 + restitution) * vn) *^ nrm
                                | otherwise = p.vel - vn *^ nrm
                           in p
                                { pos = p.pos + (d + 1e-5) *^ nrm
                                , vel = v
                                , slipping = p.slipping || walkable
                                }
                    )
                    (onGround || ground)

-- | Checkpoints, orbs and kill zones (9). After the finish nothing kills.
triggers :: Level -> Bool -> PlayerState -> (PlayerState, Bool)
triggers level onGround p
  | isJust p.finishedAt = (withOrbs, False)
  | any (isJust . capsuleContact cap . (.poly)) level.killZones = (p, True)
  | not onGround = (withOrbs, False)
  | reached <- reachCheckpoint withOrbs, reached.checkpoint /= p.checkpoint = (reached{orbNotice = Nothing}, False)
  | Just notice <- missingOrbs withOrbs = (withOrbs{orbNotice = Just notice}, True)
  | any (inCircle p.pos) (drop p.checkpoint level.checkpoints) = (withOrbs, False)
  -- Ground during GA doesn't reset.
  | isJust p.ga = (withOrbs, False)
  | bhopReady p = (withOrbs, False)
  | otherwise = (withOrbs, True)
  where
    withOrbs = foldl' takeOrb p (zip [0 ..] level.orbs)
    cap = capsule p
    takeOrb q (i, o)
      | Set.member i q.collected || not (capsuleOverlapsSphere cap o.orbCentre o.orbRadius) = q
      | otherwise = case o.orbKind of
          Refresh -> q{collected = Set.insert i q.collected, cooldown = 0, gaLeft = addUses 1 q.gaLeft}
          RequiredFor _ -> q{collected = Set.insert i q.collected}
    requiredFor q = [i | (i, o) <- zip [0 ..] level.orbs, o.orbKind == RequiredFor (q.checkpoint + 1)]
    missingOrbs q
      | Just cp <- level.checkpoints !? (q.checkpoint + 1)
      , inCircle q.pos cp
      , need <- requiredFor q
      , have <- length (filter (`Set.member` q.collected) need)
      , have < length need =
          Just OrbNotice{orbsHave = have, orbsNeed = length need, noticeLeft = orbNoticeTime}
      | otherwise = Nothing
    reachCheckpoint q
      | Just cp <- level.checkpoints !? next
      , inCircle q.pos cp
      , all (`Set.member` q.collected) (requiredFor q) =
          q
            { checkpoint = next
            , gaLeft = if finishing then Unlimited else cp.cpGa
            , collected = Set.fromList [i | (i, o) <- zip [0 ..] level.orbs, Set.member i q.collected, laterRequirement o.orbKind]
            , finishedAt = if finishing then Just q.ticks else q.finishedAt
            }
      | otherwise = q
      where
        next = q.checkpoint + 1
        finishing = isNothing (level.checkpoints !? (next + 1))
        laterRequirement = \case
          RequiredFor m -> m > next
          Refresh -> False

inCircle :: Vec -> Checkpoint -> Bool
inCircle feet cp = norm (horizontal (feet - cp.cpCentre)) <= cp.cpRadius

-- | The landing jump (5.2).
landingJump :: PlayerState -> PlayerState -> PlayerState
landingJump before after
  | before.grounded || not after.grounded = after
  | bhopReady after =
      after
        { vel = withY jumpVelocity after.vel
        , grounded = False
        , slipping = False
        , bhopStored = False
        , ga = Nothing
        , cooldown = if isJust after.ga then gaCooldown else after.cooldown
        }
  | otherwise = after

-- | Whether a tick had a landing jump, from the states before and after it.
bhopped :: PlayerState -> PlayerState -> Bool
bhopped before after =
  before.bhopStored && not before.grounded && not after.bhopStored && after.vel.y > 0

bhopReady :: PlayerState -> Bool
bhopReady p = p.bhopStored && Set.member Jump p.held && maybe True (.gaCoast) p.ga

timers :: PlayerState -> PlayerState
timers p =
  p
    { ticks = if isJust p.finishedAt then p.ticks else p.ticks + 1
    , cooldown = if isJust p.ga then p.cooldown else max 0 (p.cooldown - tickDt)
    , launchHeld = p.launchHeld && not p.grounded
    , bhopStored = p.bhopStored || p.grounded || p.slipping
    , orbNotice = mfilter ((> 0) . (.noticeLeft)) ((\n -> n{noticeLeft = n.noticeLeft - tickDt}) <$> p.orbNotice)
    }
