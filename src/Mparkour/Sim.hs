-- | The movement rules, as a pure fixed-tick step (AGENTS.md sections 4-6 and 12).
--
-- Nothing here reads the renderer, the DOM or a clock: a run is the level, the
-- sim rate and an input log, and replaying the log reproduces the run.
module Mparkour.Sim (
  -- * Input
  Action (..),
  EventKind (..),
  Event (..),
  TargetPriority (..),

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
  playerHeight,
  gaTarget,
  canGa,
  hasUse,
  runSeconds,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter)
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

-- | 'Respawn' (R) sends the player back to the last checkpoint; it is input
-- like any other, so it is in the log and replays.
data EventKind = Press Action | Release Action | Look | Respawn
  deriving stock (Show, Read, Eq)

-- | A timestamped input command. Every event carries the look direction at its
-- time, so a slingshot uses the exact direction at the key press.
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

-- | The "GA Target Priority" setting (6.4). Part of the run, since it changes outcomes.
data TargetPriority = PreferBeam | PreferFacing | FacingOnly
  deriving stock (Show, Read, Eq)

-- * State

-- | An active GA.
data Ga = Ga
  { gaCrystal :: Int
  , gaTime :: Double
  , gaCharge :: Double
  , gaUnseen :: Double
  -- ^ How long the latched target has been out of sight.
  , gaPull :: Double
  -- ^ The eased flight speed this tick.
  , gaCoast :: Bool
  -- ^ The eased speed fell below the release speed: GA no longer pulls, the
  --   player falls with the velocity they had (the dip), and GA ends on landing.
  , gaDir :: Vec
  -- ^ The current flight direction.
  , gaVel :: Vec
  -- ^ The flight velocity. It starts from the player's velocity and blends
  --   toward the flight direction; collisions slide the player but don't change
  --   it, so a blocked GA keeps pushing (6.1) and an inherited crouch velocity
  --   survives the ground contact that follows.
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
  -- ^ Held up by a slippery surface: still the air state (no friction, no
  --   jump), but safe, and it stores a bhop.
  , crouched :: Bool
  , ga :: Maybe Ga
  , cooldown :: Double
  , launchHeld :: Bool
  -- ^ Launched with GA held and still holding it: no air drain until release or landing.
  , grace :: Double
  -- ^ Time left in which a jump or crouch still launches after Cancel GA.
  , graceCharge :: Double
  , bhopStored :: Bool
  -- ^ One stored landing jump (5.2). Standing on anything safe stores it, a
  --   jump off the ground or a landing jump uses it up, so leaving the ground
  --   without jumping (walking off, GA) gives exactly one bhop, and touching a
  --   safe surface mid-route stores a new one (Bhop Reset).
  , beam :: Maybe (Int, Double)
  -- ^ The beamed crystal, and how long it has been out of sight or range.
  , gaArmed :: Bool
  -- ^ GA was pressed and hasn't started yet. While GA stays held, it starts
  --   the first tick a target and the cooldown allow (the GA buffer).
  , gaLeft :: GaLimit
  -- ^ GA uses left in this section.
  , checkpoint :: Int
  , collected :: Set Int
  , ticks :: Int
  -- ^ The run timer, in ticks.
  , finishedAt :: Maybe Int
  , deaths :: Int
  , orbNotice :: Maybe OrbNotice
  -- ^ Shown after landing in the next checkpoint without its required orbs,
  --   which resets you.
  , priority :: TargetPriority
  }
  deriving stock (Show, Eq)

-- | Landed in the next checkpoint with only some of the orbs it requires:
-- how many were collected, how many it needs, and how much longer to show it.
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

newPlayer :: Level -> TargetPriority -> PlayerState
newPlayer level prio =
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
      , ga = Nothing
      , cooldown = 0
      , launchHeld = False
      , grace = 0
      , graceCharge = 0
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
      , priority = prio
      }

newGame :: Level -> [TargetPriority] -> GameState
newGame level prios = GameState{tick = 0, players = map (newPlayer level) prios}

-- | Back to the current checkpoint, with GA state, charge and cooldown reset.
-- Failing before the first checkpoint after the start also restarts the run
-- timer, since nothing of the run is kept. The look direction is input, so it
-- is left alone.
respawn :: Level -> PlayerState -> PlayerState
respawn level p = case level.checkpoints !? p.checkpoint of
  Nothing -> p
  Just cp ->
    p
      { pos = cp.cpCentre
      , vel = 0
      , grounded = False
      , slipping = False
      , ga = Nothing
      , cooldown = 0
      , launchHeld = False
      , grace = 0
      , bhopStored = False
      , beam = Nothing
      , gaArmed = False
      , gaLeft = if isJust p.finishedAt then Unlimited else cp.cpGa
      , collected = Set.empty
      , ticks = if p.checkpoint == 0 && isNothing p.finishedAt then 0 else p.ticks
      }

-- * Queries

playerHeight :: PlayerState -> Double
playerHeight p = if p.crouched then crouchHeight else standHeight

capsuleAt :: Double -> Vec -> Capsule
capsuleAt h feet = Capsule (feet + V3 0 playerRadius 0) (feet + V3 0 (h - playerRadius) 0) playerRadius

capsule :: PlayerState -> Capsule
capsule p = capsuleAt (playerHeight p) p.pos

centre :: PlayerState -> Vec
centre p = p.pos + V3 0 (playerHeight p / 2) 0

eyePos :: PlayerState -> Vec
eyePos p = p.pos + V3 0 (playerHeight p - eyeBelowTop) 0

lookDir :: PlayerState -> Vec
lookDir p = dirOf p.yaw p.pitch

-- | The slingshot direction: the look direction lifted by 'slingLift', capped at straight up.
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

-- | A crystal by its index, if the level has it.
crystalCentre :: Level -> Int -> Maybe Vec
crystalCentre level i = (.crystalPos) <$> level.crystals !? i

-- | Nothing solid between two points.
lineOfSight :: Level -> Vec -> Vec -> Bool
lineOfSight level from to = not (any (segmentHitsPoly from to . (.poly)) level.solids)

-- | The crystal nearest the crosshair inside the facing cone, in range and in sight.
facingTarget :: Level -> PlayerState -> Double -> Maybe Int
facingTarget level p range =
  fmap snd . listToMaybe . sortOn (Down . fst) $
    [ (c, i)
    | (i, crystal) <- zip [0 ..] level.crystals
    , let d = crystal.crystalPos - eye
          dist = norm d
          c = dot (lookDir p) d / dist
    , dist <= range
    , dist > 1e-6
    , c >= facingCosine
    , lineOfSight level eye crystal.crystalPos
    ]
  where
    eye = eyePos p

-- | The crystal GA would fly to now, by the target priority setting (6.4).
gaTarget :: Level -> PlayerState -> Maybe Int
gaTarget level p = case p.priority of
  PreferBeam -> beamed <|> facing
  PreferFacing -> facing <|> beamed
  FacingOnly -> facing
  where
    facing = facingTarget level p gaRange
    beamed = do
      (i, _) <- p.beam
      crystal <- crystalCentre level i
      guard (norm (crystal - eyePos p) <= gaRange)
      pure i

-- | Whether a GA press would start a flight now.
canGa :: Level -> PlayerState -> Bool
canGa level p = isNothing p.ga && p.cooldown <= 0 && hasUse p && isJust (gaTarget level p)

-- | Whether the player has a GA use left in this section.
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

-- | Runs a player through an input log for a number of ticks, giving the state
-- after every tick. Tests and replays use this.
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
    -- 1-2. Input events in order; crouch velocity is applied as they come.
    p1 = foldl' (applyEvent level) p0 events
    -- 3. GA start (after the crouch velocity), flight, arrival, expiry; and the beam.
    p2 = updateGa level (updateBeam level p1)
    -- 4-5, 8. Desired velocity, acceleration, gravity, glide; friction only
    -- if grounded at the start of the tick and no jump happened.
    p3 = integrate level p2
    -- 6. Move and collide (9. triggers are checked at every sub-step).
    (p4, died) = moveAndCollide level p3
    -- 7. Landing jump.
    p5 = landingJump p3 p4
   in
    timers level (if died then respawn level p5{deaths = p5.deaths + 1} else p5)

applyEvent :: Level -> PlayerState -> Event -> PlayerState
applyEvent level p0 e = case e.evKind of
  Look -> p
  Respawn -> respawn level p
  Press a
    | Set.member a p.held -> p
    | otherwise -> press level a p{held = Set.insert a p.held}
  Release a
    | Set.member a p.held -> release level a p{held = Set.delete a p.held}
    | otherwise -> p
  where
    p = p0{yaw = e.evYaw, pitch = e.evPitch}

launchCharge :: PlayerState -> Maybe Double
launchCharge p = case p.ga of
  Just g -> Just g.gaCharge
  Nothing | p.grace > 0 -> Just p.graceCharge
  Nothing -> Nothing

-- | Ends GA (and starts the cooldown) for a launch, which may be cancelled while GA is still held.
launch :: Vec -> PlayerState -> PlayerState
launch v p =
  p
    { vel = v
    , ga = Nothing
    , cooldown = gaCooldown
    , grace = 0
    , launchHeld = Set.member GA p.held
    , grounded = False
    , slipping = False
    }

press :: Level -> Action -> PlayerState -> PlayerState
press level a p = case a of
  Jump
    -- Slingshot (6.3): along the look direction at the press, lifted by 'slingLift'.
    | Just c <- launchCharge p -> launch (lerp slingMin slingMax c *^ slingDir p) p
    -- A jump off the ground uses up the stored bhop.
    | p.grounded -> p{vel = withY jumpVelocity (horizontal p.vel), grounded = False, bhopStored = False}
    -- In the air, jump only starts a glide (while held).
    | otherwise -> p
  Crouch
    -- Superjump (6.3): straight up; the horizontal velocity is dropped.
    | Just c <- launchCharge p -> (launch (lerp superjumpMin superjumpMax c *^ up) p){crouched = True}
    -- No crouching in the air.
    | not p.grounded -> p
    -- Crouch is velocity (5.1).
    | otherwise -> p{crouched = True, vel = withY (min p.vel.y (-crouchDownVel)) p.vel}
  GA -> p{gaArmed = isNothing p.ga}
  Beam -> p{beam = fmap (,0) (facingTarget level p beamRange)}
  -- Movement keys are read from 'held' each tick.
  Forward -> p
  Back -> p
  StrafeLeft -> p
  StrafeRight -> p

release :: Level -> Action -> PlayerState -> PlayerState
release level a p = case a of
  GA
    | Just g <- p.ga -> cancelGa g p{gaArmed = False}
    -- Releasing after a launch cuts nothing: the air drain just starts.
    | p.launchHeld -> p{launchHeld = False, gaArmed = False}
    | otherwise -> p{gaArmed = False}
  Crouch -> tryUncrouch level p
  Forward -> p
  Back -> p
  StrafeLeft -> p
  StrafeRight -> p
  Jump -> p
  Beam -> p

-- | Cancel GA (6.3): the player keeps their velocity, and the air drain
-- brings it back down. [measured: releasing cuts nothing]
cancelGa :: Ga -> PlayerState -> PlayerState
cancelGa g p =
  p
    { ga = Nothing
    , cooldown = gaCooldown
    , grace = launchGrace
    , graceCharge = g.gaCharge
    }

-- | Stands up if there is room: the uncrouch velocity (5.1) and the taller capsule.
tryUncrouch :: Level -> PlayerState -> PlayerState
tryUncrouch level p
  | not p.crouched || Set.member Crouch p.held = p
  | any (isJust . capsuleContact (capsuleAt standHeight p.pos) . (.poly)) level.solids = p
  | otherwise = p{crouched = False, vel = withY (max p.vel.y crouchUpVel) p.vel}

updateBeam :: Level -> PlayerState -> PlayerState
updateBeam level p = case p.beam of
  Nothing -> p
  Just (i, lost)
    | Just crystal <- crystalCentre level i
    , norm (crystal - eyePos p) <= beamRange && lineOfSight level (eyePos p) crystal ->
        p{beam = Just (i, 0)}
    | lost + tickDt > sightGrace -> p{beam = Nothing}
    | otherwise -> p{beam = Just (i, lost + tickDt)}

updateGa :: Level -> PlayerState -> PlayerState
updateGa level p = case p.ga of
  Nothing
    | p.gaArmed && p.cooldown <= 0 && hasUse p
    , Just i <- gaTarget level p ->
        updateGa level (startGa level i p)
    | otherwise -> p
  Just g -> maybe (endGa p) (fly level g p) (crystalCentre level g.gaCrystal)

endGa :: PlayerState -> PlayerState
endGa p = p{ga = Nothing, cooldown = gaCooldown}

-- | One tick of a GA flight toward the crystal at the given position.
fly :: Level -> Ga -> PlayerState -> Vec -> PlayerState
fly level g p crystal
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
                , gaCoast = g.gaCoast || pull < c.gcRelease
                , gaDir = dir
                }
        }
  where
    c = level.gaCurve
    dist = norm (crystal - centre p)
    unseen = if lineOfSight level (eyePos p) crystal then 0 else g.gaUnseen + tickDt
    -- Full speed, easing out near the target (6.1).
    pull = min c.gcSpeed (c.gcEase * dist)
    -- How far into the end window the flight is, 0 to 1.
    e = clamp01 ((c.gcEndWindow - dist) / max 1e-6 c.gcEndWindow)
    -- Main phase: straight at the target, whatever the camera does. End
    -- window: the direction blends toward the camera forward (6.1).
    toward = normOr g.gaDir (crystal - centre p)
    w = c.gcEndBlend * e
    dir = normOr toward ((1 - w) *^ toward + w *^ lookDir p)

-- | Latches GA onto a crystal and uses up a GA. The flight starts from the
-- player's velocity (6.1).
startGa :: Level -> Int -> PlayerState -> PlayerState
startGa level i p =
  p
    { ga =
        Just
          Ga
            { gaCrystal = i
            , gaTime = 0
            , gaCharge = 0
            , gaUnseen = 0
            , gaPull = 0
            , gaCoast = False
            , gaDir = maybe (lookDir p) (\crystal -> normOr (lookDir p) (crystal - centre p)) (crystalCentre level i)
            , gaVel = p.vel
            }
    , gaArmed = False
    , gaLeft = addUses (-1) p.gaLeft
    , launchHeld = False
    , grace = 0
    }

-- | Moves the velocity toward the target by at most maxDelta.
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
    -- Released: GA no longer pulls; it falls like the air, with no steering.
    | g.gaCoast -> p{vel = air 0, ga = Just g{gaVel = air 0}}
    -- No steering in GA: the movement keys do nothing until a launch or cancel.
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
    -- Gravity, glide, the drain above the air speed, and Quake-style air control.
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
          ac = level.airControl
          h
            | p.launchHeld || s0 <= ac.acMaxSpeed = h0
            | otherwise = ((ac.acMaxSpeed + (s0 - ac.acMaxSpeed) * (1 - ac.acDrain * tickDt)) / s0) *^ h0
          s = norm h
          h'
            | wish == 0 = h
            | otherwise = case ac.acMode of
                Accelerate -> accelerate
                Rotate -> rotateToward (ac.acTurnRate * pi / 180)
                Hybrid -> rotateToward (max (ac.acTurnRate * pi / 180) (ac.acAccel / max 1e-6 s))
          -- The keys steer at 'acAccel': under the air speed they push the
          -- velocity toward the wished one, never past 'acMaxSpeed'; above it
          -- they only turn it, so faster flights turn slower. [measured: 5.5
          -- m/s held while turning; at 14 m/s about 70 deg/s, at 8 m/s about
          -- 140 deg/s]
          accelerate
            | s > ac.acMaxSpeed = let turned = approach h (s *^ wish) (ac.acAccel * tickDt) in if norm turned < 1e-6 then turned else (s / norm turned) *^ turned
            | otherwise = approach h (ac.acMaxSpeed *^ wish) (ac.acAccel * tickDt)
          -- Turns the heading toward the wish at a rate (rad/s) and builds
          -- the speed up to the air speed.
          rotateToward rate =
            let heading = if s < 1e-6 then wish else (1 / s) *^ h
                side = heading.x * wish.z - heading.z * wish.x
                angle = atan2 (abs side) (dot heading wish)
                turn = signum' side * min angle (rate * tickDt)
                dir = V3 (heading.x * cos turn - heading.z * sin turn) 0 (heading.x * sin turn + heading.z * cos turn)
                s' = if s < ac.acMaxSpeed then min ac.acMaxSpeed (s + ac.acAccel * tickDt) else s
             in s' *^ dir
          signum' x = if x < 0 then -1 else 1
       in withY vy' h'
    -- Walking backwards is slower; diagonals in between.
    backpedal = 1 - backpedalSlowdown * max 0 (-(dot (wishDir p) (forwardDir p)))

-- | Collide-and-slide in sub-steps short enough that nothing tunnels. Also
-- checks the triggers at every sub-step, so fast movement can't skip them.
-- Returns whether the player died.
moveAndCollide :: Level -> PlayerState -> (PlayerState, Bool)
moveAndCollide level p0 = go n p0{grounded = False, slipping = False}
  where
    n = max 1 (ceiling (norm p0.vel * tickDt / maxSubstep)) :: Int
    go 0 p = (p, False)
    go k p =
      let moved = p{pos = p.pos + (tickDt / fromIntegral n) *^ p.vel}
          (resolved, onGround) = resolve (4 :: Int) moved False
          (triggered, dead) = triggers level onGround resolved
       in if dead then (triggered, True) else go (k - 1) triggered
    resolve 0 p onGround = (p, onGround)
    resolve iters p onGround =
      let cap = capsule p
          contacts = [(d, nrm, s.material) | s <- level.solids, Just (d, nrm) <- [capsuleContact cap s.poly]]
       in case sortOn (\(d, _, _) -> Down d) contacts of
            [] -> (p, onGround)
            -- The deepest contact first.
            (d, nrm, mat) : _ ->
              let vn = dot p.vel nrm
                  walkable = nrm.y >= walkableNormalY
                  ground = walkable && mat == Ground
               in resolve
                    (iters - 1)
                    ( if ground
                        then
                          {- Ground holds you where you stand: it pushes straight
                          up, and takes away only the vertical velocity that
                          goes into it. Pushing along the normal instead would
                          make the slanted normal of an edge (or a slope) nudge
                          you sideways every tick, under gravity alone, so you
                          would slowly slide off. -}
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

-- | Checkpoints, orbs and kill zones (9). Standing on the ground outside the
-- current checkpoint's circle and the ones ahead is a death (old checkpoints
-- count as ground); standing in the next one reaches it. After the finish
-- the run is in free mode: nothing kills.
triggers :: Level -> Bool -> PlayerState -> (PlayerState, Bool)
triggers level onGround p
  | isJust p.finishedAt = (withOrbs, False)
  | any (isJust . capsuleContact cap . (.poly)) level.killZones = (p, True)
  | not onGround = (withOrbs, False)
  | reached <- reachCheckpoint withOrbs, reached.checkpoint /= p.checkpoint = (reached{orbNotice = Nothing}, False)
  -- Landing in the next checkpoint without its required orbs resets you.
  | Just notice <- missingOrbs withOrbs = (withOrbs{orbNotice = Just notice}, True)
  | any (inCircle p.pos) (drop p.checkpoint level.checkpoints) = (withOrbs, False)
  -- A landing jump leaves the ground on the tick it lands, so it is safe.
  | bhopReady p = (withOrbs, False)
  | otherwise = (withOrbs, True)
  where
    withOrbs = foldl' takeOrb p (zip [0 ..] level.orbs)
    cap = capsule p
    takeOrb q (i, o)
      | Set.member i q.collected || not (capsuleOverlapsSphere cap o.orbCentre o.orbRadius) = q
      | otherwise = case o.orbKind of
          -- A refresh orb resets the cooldown and gives a GA use back.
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
            , -- Finishing starts free mode, with unlimited GA.
              gaLeft = if finishing then Unlimited else cp.cpGa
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

-- | Whether the feet are inside a checkpoint's circle.
inCircle :: Vec -> Checkpoint -> Bool
inCircle feet cp = norm (horizontal (feet - cp.cpCentre)) <= cp.cpRadius

-- | The landing jump (5.2): landing with a bhop stored and jump held jumps
-- at once, keeping the horizontal speed, and uses the bhop up.
landingJump :: PlayerState -> PlayerState -> PlayerState
landingJump before after
  | before.grounded || not after.grounded = after
  | bhopReady after =
      after
        { vel = withY jumpVelocity after.vel
        , grounded = False
        , slipping = False
        , bhopStored = False
        , -- Landing ends a GA that has stopped pulling.
          ga = Nothing
        , cooldown = if isJust after.ga then gaCooldown else after.cooldown
        }
  | otherwise = after

-- | Landing now would be a landing jump: a bhop stored, jump held, and not
-- in a GA that is still pulling.
bhopReady :: PlayerState -> Bool
bhopReady p = p.bhopStored && Set.member Jump p.held && maybe True (.gaCoast) p.ga

timers :: Level -> PlayerState -> PlayerState
timers level p =
  tryUncrouch
    level
    p
      { ticks = if isJust p.finishedAt then p.ticks else p.ticks + 1
      , cooldown = if isJust p.ga then p.cooldown else max 0 (p.cooldown - tickDt)
      , launchHeld = p.launchHeld && not p.grounded
      , -- Ending a tick on safe ground stores a bhop (a death respawns first).
        bhopStored = p.bhopStored || p.grounded || p.slipping
      , grace = max 0 (p.grace - tickDt)
      , orbNotice = mfilter ((> 0) . (.noticeLeft)) ((\n -> n{noticeLeft = n.noticeLeft - tickDt}) <$> p.orbNotice)
      }
