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
  dirOf,
  chargeOf,
  launchVelocity,
  stopFrom,
  arrivalSpeed,
  centre,
  activeCrystals,
  gaTarget,
  canGa,
  hasUse,
  bhopped,
  runSeconds,
  lineOfSight,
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
  , gaTime :: Double
  , gaUnseen :: Double
  -- ^ How long the latched target has been out of sight.
  , gaPull :: Double
  -- ^ The eased flight speed this tick. 0 before GA starts to pull and after it has arrived.
  , gaCoast :: Bool
  -- ^ GA no longer pulls (the dip); it ends on landing.
  , gaDir :: Vec
  -- ^ The current flight direction.
  , gaVel :: Vec
  -- ^ Starts from the player's velocity and turns to 'gaDir'; collisions
  --   don't change it, so a blocked GA keeps pushing (6.1).
  , gaCarry :: Double
  -- ^ How fast the body was sinking or rising when GA started ('heightVel').
  --   It keeps moving that way while GA pulls (5.1).
  , gaTall :: Double
  -- ^ The height two ticks before GA started. Below it, crouching pulls the feet up. [measured]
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
  -- ^ Time until the next GA (s). It stands still while GA is active and during a boost.
  , boost :: Double
  -- ^ Time left of the boost after a launch (s): no air drain while GA is held (6.3).
  , bhopStored :: Bool
  -- ^ One stored landing jump (5.2): stored on safe ground, used by a jump.
  , beam :: Maybe (Vec, Double)
  -- ^ The beamed crystal, and how long it has been out of sight or range. The
  --   beam stays attached when the crystal moves.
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
newPlayer level = respawn level unplaced

-- | A player at the start of a run, before 'respawn' puts them on the course.
unplaced :: PlayerState
unplaced =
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
    , boost = 0
    , bhopStored = False
    , beam = Nothing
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

-- | Back to the current checkpoint. Only the look, the held keys and the run's
-- progress stay. In the first section the timer restarts too.
respawn :: Level -> PlayerState -> PlayerState
respawn level p = case level.checkpoints !? p.checkpoint of
  Nothing -> p
  Just cp ->
    unplaced
      { pos = cp.cpCentre
      , yaw = p.yaw
      , pitch = p.pitch
      , -- A GA key still held from before doesn't start one here.
        held = Set.delete GA p.held
      , gaLeft = if isJust p.finishedAt then Unlimited else cp.cpGa
      , checkpoint = p.checkpoint
      , ticks = if p.checkpoint == 0 && isNothing p.finishedAt then 0 else p.ticks
      , finishedAt = p.finishedAt
      , deaths = p.deaths
      , orbNotice = p.orbNotice
      }

-- * Queries

capsuleAt :: Double -> Vec -> Capsule
capsuleAt h feet = Capsule (feet + V3 0 playerRadius 0) (feet + V3 0 (h - playerRadius) 0) playerRadius

-- | The player's body with some height. In the air, crouching pulls the feet up. [measured]
bodyOf :: PlayerState -> Double -> Capsule
bodyOf p h = capsuleAt h (p.pos + V3 0 (max 0 (tall - h)) 0)
  where
    tall = maybe (if p.grounded then h else standHeight) (.gaTall) p.ga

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

-- | The velocity of a launch (6.3) from its charge and look direction. A superjump looks
-- straight up.
launchVelocity :: Double -> Vec -> Vec
launchVelocity charge dir = lerp ahead upright steep *^ normalize (dir + V3 0 (lerp liftMin liftMax charge) 0)
  where
    ahead = lerp slingMin slingMax charge
    upright = lerp superjumpMin superjumpMax charge
    steep = min 1 (abs (atan2 dir.y (norm (horizontal dir))) / steepestPitch)

-- | The direction of a yaw and a pitch.
dirOf :: Double -> Double -> Vec
dirOf yaw pitch = V3 (-(sin yaw * cos pitch)) (sin pitch) (-(cos yaw * cos pitch))

-- | Straight ahead along the ground.
forwardDir :: PlayerState -> Vec
forwardDir p = V3 (-(sin p.yaw)) 0 (-(cos p.yaw))

-- | The horizontal direction the movement keys ask for (zero if none).
wishDir :: PlayerState -> Vec
wishDir p = normOr 0 ((key Forward - (1 - backpedalSlowdown) * key Back) *^ forwardDir p + (key StrafeRight - key StrafeLeft) *^ right)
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

-- | The orbs of some kinds, by their places in the level's list.
orbsWhere :: (OrbKind -> Bool) -> Level -> Set Int
orbsWhere wanted level = Set.fromDistinctAscList [i | (i, o) <- zip [0 ..] level.orbs, wanted o.orbKind]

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
canGa level p = isNothing p.ga && ready p && isJust (gaTarget level p)

-- | Off cooldown, and with a GA left.
ready :: PlayerState -> Bool
ready p = p.cooldown <= 0 && hasUse p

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

-- | Ends GA with a launch.
launch :: Ga -> Vec -> PlayerState -> PlayerState
launch g dir p =
  p
    { vel = launchVelocity (chargeOf g.gaTime) dir
    , ga = Nothing
    , boost = boostTime
    , grounded = False
    , slipping = False
    }

press :: Level -> Action -> PlayerState -> PlayerState
press level a p = case a of
  Jump
    -- Slingshot (6.3).
    | Just g <- p.ga -> launch g (lookDir p) p
    | p.grounded -> p{vel = withY jumpVelocity (horizontal p.vel), grounded = False, bhopStored = False}
    -- In the air, jump only glides (while held).
    | otherwise -> p
  Crouch
    -- Superjump (6.3): straight up.
    | Just g <- p.ga -> launch g up p
    -- Otherwise 'easeHeight' reads it from 'held'.
    | otherwise -> p
  -- 'updateGa' reads it from 'held'.
  GA -> p
  Beam -> p{beam = (,0) <$> facingTarget level p beamRange}
  Forward -> p
  Back -> p
  StrafeLeft -> p
  StrafeRight -> p

-- | Letting go of GA cancels it (6.3). The other keys only matter while held.
release :: Action -> PlayerState -> PlayerState
release a p
  | a == GA = endGa p
  | otherwise = p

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
    fits h = not (any (isJust . capsuleContact (bodyOf p h) . (.poly)) level.solids)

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
    | Set.member GA p.held && ready p
    , Just crystal <- gaTarget level p ->
        updateGa level (startGa crystal p)
    | otherwise -> p
  Just g -> fly level g p

-- | Ends an active GA. The player keeps their velocity.
endGa :: PlayerState -> PlayerState
endGa p = p{ga = Nothing}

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
                , gaUnseen = unseen
                , gaPull = pull
                , gaCoast = coast
                , gaDir = dir
                , gaCarry = if coast then 0 else g.gaCarry
                }
        }
  where
    c = level.gaCurve
    left = g.gaStop - centre p
    dir = normOr g.gaDir left
    unseen = if lineOfSight level (eyePos p) g.gaGoal then 0 else g.gaUnseen + tickDt
    easing = (c.gcSpeed - c.gcRelease) / c.gcEase
    pull
      | g.gaCoast = 0
      | otherwise = lerp (arrivalSpeed c.gcRelease (norm g.gaVel *^ dir)) c.gcSpeed (min 1 (norm left / easing))
    -- It has arrived once its flight, without the motion it carries along, is past the stop.
    coast = g.gaCoast || (g.gaPull > 0 && dot (left + V3 0 (g.gaCarry * tickDt) 0) g.gaDir <= 0)

-- | The part of a velocity that GA lets the player keep when it arrives (6.1).
arriving :: Double -> Vec -> Vec
arriving top v = withY (clampTo gaReleaseSteep v.y) (min 1 (top / max 1e-9 (norm h)) *^ h)
  where
    h = horizontal v

-- | The speed that GA slows down to on its way, for its velocity.
arrivalSpeed :: Double -> Vec -> Double
arrivalSpeed top = min (top + gaReleaseBonus) . norm . arriving top

-- | Latches GA onto the crystal and uses up a GA.
startGa :: Vec -> PlayerState -> PlayerState
startGa crystal p =
  p
    { ga =
        Just
          Ga
            { gaGoal = crystal
            , gaStop = stopFrom (centre p) crystal
            , gaTime = 0
            , gaUnseen = 0
            , gaPull = 0
            , gaCoast = False
            , gaDir = lookDir p
            , gaVel = p.vel
            , gaCarry = clampTo gaCarryLimit (gaCarried * p.heightVel)
            , gaTall = min standHeight (p.height - p.heightVel * tickDt * (1 + exp (crouchEase * tickDt)))
            }
    , cooldown = gaCooldown
    , gaLeft = addUses (-1) p.gaLeft
    , boost = 0
    }

-- | Where a GA to a crystal stops (6.1), for the player's 'centre'.
stopFrom :: Vec -> Vec -> Vec
stopFrom from crystal = crystal + min (norm side) (max 0 (gaShort - gaCloser * abs away.y)) *^ normOr 0 side + V3 0 (gaAbove + gaHigher * max 0 away.y) 0
  where
    away = from - crystal
    side = horizontal away

clampTo :: Double -> Double -> Double
clampTo m = max (-m) . min m

approach :: Vec -> Vec -> Double -> Vec
approach v target maxDelta
  | m <= maxDelta = target
  | otherwise = v + (maxDelta / m) *^ d
  where
    d = target - v
    m = norm d

integrate :: Level -> PlayerState -> PlayerState
integrate level p = case p.ga of
  -- A launch starts at its full speed.
  _ | p.boost >= boostTime -> p
  Just g
    | not g.gaCoast -> flown (pulled g)
    | g.gaPull > 0 -> flown (arriving level.gaCurve.gcRelease p.vel)
    -- GA no longer pulls, so this is a fall like any other: the keys turn it (6.1).
    | otherwise -> flown air
    where
      flown v = p{vel = v, ga = Just g{gaVel = v}}
  Nothing
    | p.grounded -> p{vel = withY (p.vel.y - gravity * tickDt) running}
    | otherwise -> p{vel = air}
  where
    -- Up to speed along the flight, while the velocity to the side fades out.
    pulled g =
      let along = dot g.gaVel g.gaDir
          fading = max 0 (1 - tickDt / max tickDt (gaBlend + tickDt - g.gaTime))
          speed = along + clampTo (level.gaCurve.gcAccel * tickDt) (g.gaPull - along)
       in speed *^ g.gaDir + fading *^ (g.gaVel - along *^ g.gaDir)
    h = horizontal p.vel
    running = steer topSpeed groundAccel (approach h 0 (friction * tickDt))
    air = withY (falling p.vel.y) (steer (max topSpeed (norm drained)) airAccel drained)
    -- Gravity, with a drag that balances it at the top speed. In a tick the drag takes no more
    -- than the whole speed.
    falling vy
      | vy > 0 = vy - gravity * tickDt
      | otherwise = vy + min (norm p.vel) (gravity * (vy / top) * (vy / top) * tickDt) - gravity * tickDt
      where
        top = if Set.member Jump p.held then glideFallSpeed else fallSpeed
    drained
      | p.boost > 0 && Set.member GA p.held || norm h <= runSpeed = h
      | otherwise = h - (airDrain * tickDt * (norm h - runSpeed)) *^ normalize h
    -- The keys pull the velocity toward their direction. That only slows the player down
    -- in turns of more than 90 degrees; in others all of it speeds them up.
    steer fastest accel v
      | wish == 0 = v
      | dot v wish < 0 = turned
      | otherwise = min fastest (norm v + accel * tickDt) *^ normalize turned
      where
        turned = approach v (fastest *^ wish) (accel * tickDt)
    wish = wishDir p
    topSpeed = (if p.crouched then crouchSpeed else runSpeed) * (1 - backpedalSlowdown * max 0 (-(dot wish (forwardDir p))))

-- | Collide-and-slide in sub-steps, checking triggers at each. Returns whether the player died.
moveAndCollide :: Level -> PlayerState -> (PlayerState, Bool)
moveAndCollide level p0 = go n p0{grounded = False, slipping = False}
  where
    capsule p = bodyOf p0{pos = p.pos} p.height
    n = max 1 (ceiling (norm (motion p0) * tickDt / maxSubstep)) :: Int
    -- The body can move without that being velocity (5.1).
    motion p = p.vel + V3 0 (maybe 0 (.gaCarry) p.ga) 0
    go 0 p = (p, False)
    go k p =
      let moved = p{pos = p.pos + (tickDt / fromIntegral n) *^ motion p}
          (resolved, onGround) = resolve (4 :: Int) moved False
          (triggered, dead) = triggers level (capsule resolved) onGround resolved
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
triggers :: Level -> Capsule -> Bool -> PlayerState -> (PlayerState, Bool)
triggers level cap onGround p
  | isJust p.finishedAt = (withOrbs, False)
  | any (isJust . capsuleContact cap . (.poly)) level.killZones = (p, True)
  | not onGround = (withOrbs, False)
  | reached <- reachCheckpoint withOrbs, reached.checkpoint /= p.checkpoint = (reached{orbNotice = Nothing}, False)
  | Just notice <- missingOrbs withOrbs = (withOrbs{orbNotice = Just notice}, True)
  -- Outside the circles the ground kills, but not during a GA or on a landing jump.
  | otherwise = (withOrbs, not (any (inCircle p.pos) (drop p.checkpoint level.checkpoints) || isJust p.ga || bhopReady p))
  where
    withOrbs = foldl' takeOrb p (zip [0 ..] level.orbs)
    takeOrb q (i, o)
      | Set.member i q.collected || not (capsuleOverlapsSphere cap o.orbCentre o.orbRadius) = q
      | otherwise = case o.orbKind of
          Refresh -> q{collected = Set.insert i q.collected, cooldown = if isJust q.ga then q.cooldown else 0, gaLeft = addUses 1 q.gaLeft}
          RequiredFor _ -> q{collected = Set.insert i q.collected}
    requiredFor q = orbsWhere (== RequiredFor (q.checkpoint + 1)) level
    missingOrbs q
      | Just cp <- level.checkpoints !? (q.checkpoint + 1)
      , inCircle q.pos cp
      , need <- requiredFor q
      , have <- length (Set.intersection need q.collected)
      , have < length need =
          Just OrbNotice{orbsHave = have, orbsNeed = length need, noticeLeft = orbNoticeTime}
      | otherwise = Nothing
    reachCheckpoint q
      | Just cp <- level.checkpoints !? next
      , inCircle q.pos cp
      , requiredFor q `Set.isSubsetOf` q.collected =
          q
            { checkpoint = next
            , cooldown = 0
            , gaLeft = if finishing then Unlimited else cp.cpGa
            , collected = Set.intersection (orbsWhere laterRequirement level) q.collected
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
      (endGa after)
        { vel = withY jumpVelocity after.vel
        , grounded = False
        , slipping = False
        , bhopStored = False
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
    , cooldown = if isJust p.ga || p.boost > 0 then p.cooldown else max 0 (p.cooldown - tickDt)
    , boost = max 0 (p.boost - tickDt)
    , bhopStored = p.bhopStored || p.grounded || p.slipping
    , orbNotice = mfilter ((> 0) . (.noticeLeft)) ((\n -> n{noticeLeft = n.noticeLeft - tickDt}) <$> p.orbNotice)
    }
