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
import Control.Monad (guard, mfilter)
import Data.Ix (Ix)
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
  deriving stock (Show, Eq)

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
  , bhopStored :: Bool
  , beam :: Maybe (Vec, Double)
  -- ^ The beamed crystal, and how long it has been out of sight or range.
  , gaLeft :: GaLimit
  , checkpoint :: Int
  , collected :: Set Int
  , ticks :: Int
  , finishedAt :: Maybe Int
  , deaths :: Int
  , orbNotice :: Maybe OrbNotice
  , skippedFrom :: Maybe PlayerState
  -- ^ The player when they skipped. The run stands still until they are back at that checkpoint.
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
    , stillFor = 0
    , crouched = False
    , height = standHeight
    , heightVel = 0
    , ga = Nothing
    , cooldown = 0
    , boost = 0
    , boostKept = False
    , bhopStored = False
    , beam = Nothing
    , gaLeft = Unlimited
    , checkpoint = 0
    , collected = Set.empty
    , ticks = 0
    , finishedAt = Nothing
    , deaths = 0
    , orbNotice = Nothing
    , skippedFrom = Nothing
    }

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
      , ticks = if p.checkpoint == 0 && isNothing p.finishedAt && isNothing p.skippedFrom then 0 else p.ticks
      , finishedAt = p.finishedAt
      , deaths = p.deaths
      , orbNotice = p.orbNotice
      , skippedFrom = p.skippedFrom
      }

-- | To the checkpoint this many after the current one, if there is one.
skip :: Level -> Int -> PlayerState -> PlayerState
skip level by p
  | isJust (level.checkpoints !? to) =
      respawn level . resume $
        p{checkpoint = to, finishedAt = p.ticks <$ guard (isLast level to), orbNotice = Nothing, skippedFrom = p.skippedFrom <|> Just p}
  | otherwise = p
  where
    to = p.checkpoint + by

-- | Goes on with the run if the player is back at the checkpoint that they skipped from.
resume :: PlayerState -> PlayerState
resume p = case p.skippedFrom of
  Just was | was.checkpoint == p.checkpoint -> p{deaths = was.deaths, skippedFrom = Nothing}
  _other -> p

isLast :: Level -> Int -> Bool
isLast level i = i + 1 == length level.checkpoints

-- * Queries

capsuleAt :: Double -> Vec -> Capsule
capsuleAt h feet = Capsule (feet + V3 0 playerRadius 0) (feet + V3 0 (h - playerRadius) 0) playerRadius

-- | The player's body with some height. In the air, crouching pulls the feet up, and so does
-- a GA that pulls. [measured]
bodyOf :: PlayerState -> Double -> Capsule
bodyOf p h = capsuleAt (h - tucked) (p.pos + V3 0 (tucked + max 0 (tall - h)) 0)
  where
    tucked = if any pulling p.ga then gaFeetUp else 0
    tall
      | Just g <- p.ga, pulling g || not p.grounded = g.gaTall
      | otherwise = if p.grounded then h else standHeight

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
launchVelocity charge dir = (lerp slingMin slingMax charge * (1 + steepBonus * charge * steep)) *^ normalize (dir + V3 0 (lerp liftMin liftMax charge) 0)
  where
    steep = min 1 (abs (atan2 dir.y (norm (horizontal dir))) / steepestPitch)

-- | The direction of a yaw and a pitch.
dirOf :: Double -> Double -> Vec
dirOf yaw pitch = V3 (-(sin yaw * cos pitch)) (sin pitch) (-(cos yaw * cos pitch))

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

-- | The orbs of some kinds, by their places in the level's list.
orbsWhere :: (OrbKind -> Bool) -> Level -> Set Int
orbsWhere wanted level = Set.fromDistinctAscList [i | (i, o) <- zip [0 ..] level.orbs, wanted o.orbKind]

lineOfSight :: Level -> Vec -> Vec -> Bool
lineOfSight level from to = not (any (segmentHitsPoly from to . (.poly)) level.solids)

-- | The active crystal nearest the crosshair in the facing cone, in range and in sight.
facingTarget :: Level -> PlayerState -> Double -> Maybe Vec
facingTarget level p range =
  fmap snd . listToMaybe . sortOn (Down . fst) $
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

-- * Stepping

-- | One tick for every player. Each player gets the events that fall inside
-- this tick, in timestamp order.
step :: Level -> [[Event]] -> GameState -> GameState
step level inputs g =
  GameState{tick = g.tick + 1, players = zipWith (tickPlayer level) (inputs ++ repeat []) g.players}

-- | The state after each of so many ticks of an input log.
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
tickPlayer level events start =
  let
    -- 1-2. Input events, then crouching.
    controlled = easeHeight level (foldl' (applyEvent level) start events)
    -- 3. GA and the beam.
    aimed = updateGa level (updateBeam level controlled)
    -- 4-5, 8. Acceleration, gravity, glide, friction.
    accelerated = integrate level aimed
    -- 6, 9. Move and collide, and triggers.
    (moved, died) = moveAndCollide level accelerated
    -- 7. Landing jump.
    landed = landingJump accelerated moved
   in
    timers (if died then respawn level landed{deaths = landed.deaths + 1} else landed)

applyEvent :: Level -> PlayerState -> Event -> PlayerState
applyEvent level p0 e = case e.evKind of
  Look -> p
  Respawn -> respawn level p
  Skip by -> skip level by p
  Press a
    | Set.member a p.held -> p
    | otherwise -> press level a p{held = Set.insert a p.held, boostKept = p.boostKept || a == GA && p.boost <= 0}
  Release GA -> letGo{boostKept = False}
  Release a -> p{held = Set.delete a p.held}
  LetGoGa -> letGo
  where
    p = p0{yaw = e.evYaw, pitch = e.evPitch}
    letGo = endGa p{held = Set.delete GA p.held}

-- | Ends GA with a slingshot, or straight up with a superjump (6.3).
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
press level a p
  | Just g <- p.ga, a == Jump = launch g (lookDir p) p
  | Just g <- p.ga, a == Crouch = launch g up p
  | a == Jump && p.grounded = p{vel = withY jumpVelocity (horizontal p.vel), grounded = False, bhopStored = False}
  | a == Beam = p{beam = (,0) <$> facingTarget level p beamRange}
  -- The rest is read from 'held'.
  | otherwise = p

-- | Crouches while the key is held on the ground, stands up if there is room,
-- and eases the height (5.1). A pulling GA keeps the stance it started in.
easeHeight :: Level -> PlayerState -> PlayerState
easeHeight level p = p{crouched = crouching, height = next, heightVel = (next - p.height) / tickDt}
  where
    crouching
      | any pulling p.ga = p.crouched
      | otherwise = (p.grounded && Set.member Crouch p.held) || (p.crouched && not (fits standHeight))
    target = if crouching then crouchHeight else standHeight
    eased = target + (p.height - target) * exp (-(crouchEase * tickDt))
    next = if eased <= p.height || fits eased then eased else p.height
    fits h = not (any (isJust . capsuleContact (bodyOf p h) . (.poly)) level.solids)

updateBeam :: Level -> PlayerState -> PlayerState
updateBeam level p = case p.beam of
  Nothing -> p
  Just (was, lost)
    | inRange p beamRange crystal && lineOfSight level (eyePos p) crystal -> p{beam = Just (crystal, 0)}
    | lost + tickDt > sightGrace -> p{beam = Nothing}
    | otherwise -> p{beam = Just (crystal, lost + tickDt)}
    where
      -- The beam moves with the crystal. In free mode nothing moves.
      crystal = if isJust p.finishedAt then was else fromMaybe was (listToMaybe (activeCrystals level p))

updateGa :: Level -> PlayerState -> PlayerState
updateGa level p = case p.ga of
  Just g -> fly level g p
  Nothing | Set.member GA p.held && ready p, Just crystal <- gaTarget level p -> updateGa level (startGa crystal p)
  Nothing -> p

pulling :: Ga -> Bool
pulling g = g.gaCoast <= 0

endGa :: PlayerState -> PlayerState
endGa p = p{ga = Nothing}

fly :: Level -> Ga -> PlayerState -> PlayerState
fly level g p
  | unseen > sightGrace || g.gaCoast >= gaWindow = endGa p
  | otherwise =
      p
        { ga =
            Just
              g
                { gaTime = g.gaTime + tickDt
                , gaUnseen = unseen
                , gaPull = pull
                , gaCoast = if coast then g.gaCoast + tickDt else 0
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
      | not (pulling g) = 0
      | otherwise = lerp (arrivalSpeed c.gcRelease (norm g.gaVel *^ dir)) c.gcSpeed (min 1 (norm left / easing))
    -- It has arrived once its flight, without the motion it carries along, is past the stop,
    -- or as close to it as solids let the player get.
    coast = not (pulling g) || (g.gaPull > 0 && (past || stalled))
    past = dot (left + V3 0 (g.gaCarry * tickDt) 0) g.gaDir <= 0
    stalled = norm left < gaStallRange && g.gaTime > gaBlend && dot p.vel g.gaDir < gaStall

-- | The part of a velocity that GA lets the player keep when it arrives (6.1).
arriving :: Double -> Vec -> Vec
arriving top v = withY (clampTo gaReleaseSteep v.y) (min 1 (top / max 1e-9 (norm h)) *^ h)
  where
    h = horizontal v

-- | The speed that GA slows down to on its way, for its velocity.
arrivalSpeed :: Double -> Vec -> Double
arrivalSpeed top = min (top + gaReleaseBonus) . norm . arriving top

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
            , gaCoast = 0
            , gaDir = lookDir p
            , gaVel = p.vel
            , gaCarry = clampTo gaCarryLimit (gaCarried * motion)
            , gaTall = p.height + motion * tickDt
            }
    , cooldown = gaCooldown
    , gaLeft = addUses (-1) p.gaLeft
    , boost = 0
    }
  where
    -- How fast the height goes on easing in the next tick.
    motion = p.heightVel * exp (-(crouchEase * tickDt))

-- | Where a GA to a crystal stops (6.1), for the player's 'centre'.
stopFrom :: Vec -> Vec -> Vec
stopFrom from crystal = crystal + max 0 (gaShort - gaCloser * abs away.y) *^ normOr 0 side + V3 0 (gaAbove + gaHigher * max 0 away.y) 0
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

-- | The velocity for this tick, from GA, the keys, gravity and friction.
integrate :: Level -> PlayerState -> PlayerState
integrate level p
  -- A launch starts at its full speed.
  | p.boost >= boostTime = p
  | Just g <- p.ga, pulling g = let v = pulledVelocity level.gaCurve g in p{vel = v, ga = Just g{gaVel = v}}
  | Just g <- p.ga, g.gaPull > 0 = p{vel = arriving level.gaCurve.gcRelease p.vel}
  -- Once GA no longer pulls, the player runs or falls like at any other time (6.1).
  | p.grounded = p{vel = groundVelocity p}
  | otherwise = p{vel = airVelocity p}

-- | GA gets up to speed along the flight, while the velocity to the side fades out.
pulledVelocity :: GaCurve -> Ga -> Vec
pulledVelocity curve g = speed *^ g.gaDir + fading *^ (g.gaVel - along *^ g.gaDir)
  where
    along = dot g.gaVel g.gaDir
    speed = along + clampTo (curve.gcAccel * tickDt) (g.gaPull - along)
    fading = max 0 (1 - tickDt / max tickDt (gaBlend + tickDt - g.gaTime))

-- | On the ground: friction, then the keys.
groundVelocity :: PlayerState -> Vec
groundVelocity p = withY (p.vel.y - gravity * tickDt) (steer p groundAccel (approach h 0 (slowing * tickDt)))
  where
    h = horizontal p.vel
    slowing = friction + fastFriction * max 0 (norm h - fastSpeed)

-- | In the air: what is above the run speed drains, then the keys, and the fall.
airVelocity :: PlayerState -> Vec
airVelocity p = withY (fallen p) (steer p accel drained)
  where
    accel = if p.slipping then slipperyAccel else airAccel
    h = horizontal p.vel
    drained
      | p.boost > 0 && p.boostKept || norm h <= runSpeed = h
      | otherwise = h - (airDrain * tickDt * (norm h - runSpeed)) *^ normalize h

-- | The upward speed after a tick of gravity, with a drag that balances it at the top speed.
-- In a tick the drag takes no more than the whole speed.
fallen :: PlayerState -> Double
fallen p
  | vy > 0 = vy - gravity * tickDt
  | otherwise = vy + min (norm p.vel) (gravity * (vy / top) * (vy / top) * tickDt) - gravity * tickDt
  where
    -- Standing still on a slippery surface for too long bumps the player up.
    vy = if p.stillFor >= slipperyPatience then jumpVelocity else p.vel.y
    top = if Set.member Jump p.held then glideFallSpeed else fallSpeed

-- | The keys pull a horizontal velocity toward their direction, with some acceleration. That
-- only slows the player down in turns of more than 90 degrees; in others all of it speeds
-- them up.
steer :: PlayerState -> Double -> Vec -> Vec
steer p accel v
  | wish == 0 = v
  | dot v wish <= 0 = turned
  | otherwise = min fastest (norm v + accel * tickDt) *^ normalize turned
  where
    wish = wishDir p
    turned = approach v (fastest *^ wish) (accel * tickDt)
    fastest = max topSpeed (norm v)
    topSpeed
      | p.crouched = crouchSpeed
      | otherwise = runSpeed * (1 - backpedalSlowdown * max 0 (-(dot wish (dirOf p.yaw 0))))

-- | How the body moves. It can move without that being velocity (5.1).
bodyMotion :: PlayerState -> Vec
bodyMotion p = p.vel + V3 0 (maybe 0 (.gaCarry) p.ga) 0

-- | Moves in sub-steps, checking solids and triggers at each. Returns whether the player died.
moveAndCollide :: Level -> PlayerState -> (PlayerState, Bool)
moveAndCollide level p0 = go substeps p0{grounded = False, slipping = False}
  where
    substeps = max 1 (ceiling (norm (bodyMotion p0) * tickDt / maxSubstep)) :: Int
    go 0 p = (p, False)
    go k p
      | died = (triggered, True)
      | otherwise = go (k - 1) triggered
      where
        moved = p{pos = p.pos + (1 / fromIntegral substeps) *^ onGrid (tickDt *^ bodyMotion p)}
        (settled, onGround) = if k == 1 then land moved else settle level bodyAt moved
        (triggered, died) = triggers level (bodyAt settled) onGround (not p0.grounded) settled
    -- The body keeps the stance it had before the move.
    bodyAt p = bodyOf p0{pos = p.pos} p.height
    -- The ground catches a falling player from a little above it.
    land p
      | p.vel.y < 0, caught@(_, True) <- settle level bodyAt p{pos = p.pos - V3 0 landingReach 0} = caught
      | otherwise = settle level bodyAt p
    onGrid (V3 x y z) = V3 (rounded x) (rounded y) (rounded z)
    rounded x = fromIntegral (round (x / moveGrid) :: Int) * moveGrid

-- | Where a body touches a solid.
data Contact = Contact
  { depth :: Double
  , normal :: Vec
  -- ^ The way out.
  , touched :: Material
  }

-- | Pushes a player's body out of the solids, the deepest contact first. Returns whether they
-- landed on the ground.
settle :: Level -> (PlayerState -> Capsule) -> PlayerState -> (PlayerState, Bool)
settle level bodyAt = go (4 :: Int) False
  where
    go 0 onGround p = (p, onGround)
    go tries onGround p = case sortOn (Down . (.depth)) (contacts p) of
      [] -> (p, onGround)
      c : _
        | walkable c && c.touched == Ground ->
            let landing = dot (bodyMotion p) c.normal < 0 -- Not when a launch out of the ground pushes the body up.
             in go (tries - 1) (onGround || landing) (standOn c p){grounded = p.grounded || landing}
        | otherwise -> go (tries - 1) onGround (slideOff c p)
    contacts p =
      [ Contact{depth, normal, touched = s.material}
      | s <- level.solids
      , Just (depth, normal) <- [capsuleContact (bodyAt p) s.poly]
      ]

walkable :: Contact -> Bool
walkable c = c.normal.y >= walkableNormalY

-- | Pushes straight up: along a slanted edge's normal the player would slide off.
standOn :: Contact -> PlayerState -> PlayerState
standOn c p = p{pos = p.pos + V3 0 ((c.depth + 1e-5) / c.normal.y) 0, vel = if into < 0 then withY (p.vel.y - into / c.normal.y) p.vel else p.vel}
  where
    into = dot p.vel c.normal

-- | Pushes away from a wall, a ceiling or a slippery surface. Fast players bounce off walls.
slideOff :: Contact -> PlayerState -> PlayerState
slideOff c p =
  p
    { pos = p.pos + (c.depth + 1e-5) *^ c.normal
    , vel = if into < 0 then p.vel - (bounce * into) *^ c.normal else p.vel
    , slipping = p.slipping || slope
    }
  where
    into = dot p.vel c.normal
    slope = c.touched == Slippery && c.normal.y > 0
    bounce = if not (walkable c || slope) && -into > bounceThreshold then 1 + restitution else 1

-- | Checkpoints, orbs and kill zones (9), for whether the player is on the ground and was in
-- the air before this tick. Returns whether the player died. After the finish nothing kills.
triggers :: Level -> Capsule -> Bool -> Bool -> PlayerState -> (PlayerState, Bool)
triggers level body onGround landing p
  | isJust p.finishedAt = (withOrbs, False)
  | any (isJust . capsuleContact body . (.poly)) level.killZones = (p, True)
  | not onGround = (withOrbs, False)
  | Just cp <- level.checkpoints !? next
  , inCircle p.pos cp =
      if have == need
        then (reach level cp withOrbs, False)
        else (withOrbs{orbNotice = Just (OrbNotice have need orbNoticeTime)}, True)
  | otherwise = (withOrbs, not safe)
  where
    withOrbs = takeOrbs level body p
    next = p.checkpoint + 1
    required = orbsWhere (== RequiredFor next) level
    (have, need) = (length (Set.intersection required withOrbs.collected), length required)
    -- Outside the circles the ground kills, but not during a GA or on a landing jump.
    safe = any (inCircle p.pos) (drop p.checkpoint level.checkpoints) || isJust p.ga || landing && bhopReady p

-- | Picks up the orbs that the body touches.
takeOrbs :: Level -> Capsule -> PlayerState -> PlayerState
takeOrbs level body p = foldl' take' p (zip [0 ..] level.orbs)
  where
    take' q (i, o)
      | Set.member i q.collected || not (capsuleOverlapsSphere body o.orbCentre o.orbRadius) = q
      | o.orbKind == Refresh = taken{cooldown = if isJust q.ga then q.cooldown else 0, gaLeft = addUses 1 q.gaLeft}
      | otherwise = taken
      where
        taken = q{collected = Set.insert i q.collected}

-- | Reaches the next checkpoint, which starts its section or ends the run.
reach :: Level -> Checkpoint -> PlayerState -> PlayerState
reach level cp p =
  resume
    p
      { checkpoint = next
      , cooldown = 0
      , gaLeft = if finishing then Unlimited else cp.cpGa
      , collected = Set.intersection (orbsWhere isForLater level) p.collected
      , finishedAt = if finishing then Just p.ticks else Nothing
      , orbNotice = Nothing
      }
  where
    next = p.checkpoint + 1
    finishing = isLast level next
    isForLater = \case
      RequiredFor later -> later > next
      Refresh -> False

-- | Whether the feet are in a checkpoint's circle, and not on a roof over it or below it.
inCircle :: Vec -> Checkpoint -> Bool
inCircle feet cp = norm (horizontal d) <= cp.cpRadius && abs d.y < 1
  where
    d = feet - cp.cpCentre

-- | The landing jump (5.2).
landingJump :: PlayerState -> PlayerState -> PlayerState
landingJump before after
  | after.grounded && not before.grounded && bhopReady after = after{vel = withY jumpVelocity after.vel, grounded = False, slipping = False, bhopStored = False}
  | otherwise = after

-- | Whether a tick had a landing jump, from the states before and after it.
bhopped :: PlayerState -> PlayerState -> Bool
bhopped before after =
  before.bhopStored && not before.grounded && not after.bhopStored && after.vel.y > 0

bhopReady :: PlayerState -> Bool
bhopReady p = p.bhopStored && Set.member Jump p.held && not (any pulling p.ga || p.boost > 0 && Set.member GA p.held)

timers :: PlayerState -> PlayerState
timers p =
  p
    { ticks = if isJust p.finishedAt || isJust p.skippedFrom then p.ticks else p.ticks + 1
    , cooldown = if isJust p.ga || p.boost > 0 then p.cooldown else max 0 (p.cooldown - tickDt)
    , boost = max 0 (p.boost - tickDt)
    , bhopStored = p.bhopStored || p.grounded
    , stillFor = if p.slipping && norm p.vel < stillSpeed then p.stillFor + tickDt else 0
    , orbNotice = mfilter ((> 0) . (.noticeLeft)) ((\n -> n{noticeLeft = n.noticeLeft - tickDt}) <$> p.orbNotice)
    }
