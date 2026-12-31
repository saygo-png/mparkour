-- | The movement rules, as a pure fixed-tick step (AGENTS.md sections 4-6 and 12).
module Mparkour.Sim (module Mparkour.Player, newPlayer, respawn, tickPlayer, runLog, launchVelocity, stopFrom, arrivalSpeed, bhopped) where

import Data.Set qualified as Set
import Mparkour.Level
import Mparkour.Player
import Mparkour.Prelude

-- * Starting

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
    , cancelled = Nothing
    , bhopStored = False
    , tapping = False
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
        p{checkpoint = to, finishedAt = p.ticks <$ guard (isLast level to), orbNotice = Nothing, skippedFrom = p.skippedFrom <|> Just (p.checkpoint, p.deaths)}
  | otherwise = p
  where
    to = p.checkpoint + by

-- | Goes on with the run if the player is back at the checkpoint that they skipped from.
resume :: PlayerState -> PlayerState
resume p = case p.skippedFrom of
  Just (checkpoint, deaths) | checkpoint == p.checkpoint -> p{deaths, skippedFrom = Nothing}
  _other -> p

isLast :: Level -> Int -> Bool
isLast level i = i + 1 == length level.checkpoints

-- * Stepping

-- | The state after each of so many ticks of an input log.
runLog :: Level -> PlayerState -> [Event] -> Int -> [PlayerState]
runLog level p0 events n = go 0 p0 events
  where
    go k p evs
      | k >= n = []
      | otherwise = next : go (k + 1) next later
      where
        (now, later) = span ((< fromIntegral (k + 1) * tickMs) . (.evTime)) evs
        next = tickPlayer level now p

-- | One tick, with the events that fall inside it, in timestamp order (the tick order of AGENTS.md section 5).
tickPlayer :: Level -> [Event] -> PlayerState -> PlayerState
tickPlayer level events start =
  let
    -- 1-2. Input events, then crouching.
    controlled = easeHeight level (tapped (foldl' (applyEvent level) start events))
    -- 3. GA and the beam.
    aimed = updateGa level (updateBeam level controlled)
    -- 4-5, 8. Acceleration, gravity, glide, friction.
    accelerated = integrate aimed
    -- 6, 9. Move and collide, and triggers.
    (moved, died) = moveAndCollide level accelerated
    -- 7. Landing jump.
    landed = timers (landingJump accelerated moved)
   in
    if died then respawn level landed{deaths = landed.deaths + (if isJust landed.finishedAt then 0 else 1)} else landed

applyEvent :: Level -> PlayerState -> Event -> PlayerState
applyEvent level p0 e = case e.evKind of
  Look -> p
  Respawn -> respawn level p
  Skip by -> skip level by p
  Press a
    | Set.member a p.held -> p
    | otherwise -> press level a p{held = Set.insert a p.held}
  Release GA -> letGo{boostKept = False}
  Release a -> p{held = Set.delete a p.held}
  LetGoGa -> letGo
  where
    p = p0{yaw = e.evYaw, pitch = e.evPitch}
    letGo = p{ga = Nothing, held = Set.delete GA p.held, cancelled = (\g -> (chargeOf g.gaTime, cancelWindow)) <$> p.ga <|> p.cancelled}

-- | The velocity of a launch (6.3) from its charge and look direction. A superjump looks
-- straight up.
launchVelocity :: Double -> Vec -> Vec
launchVelocity charge dir = (lerp slingMin slingMax charge * (1 + steepBonus * charge * steep)) *^ normalize (dir + V3 0 (lerp liftMin liftMax charge) 0)
  where
    steep = min 1 (abs (atan2 dir.y (norm (horizontal dir))) / steepestPitch)

-- | Ends GA with a launch at some velocity (6.3).
launch :: Vec -> PlayerState -> PlayerState
launch vel p = p{vel, ga = Nothing, cancelled = Nothing, boost = boostTime, boostKept = Set.member GA p.held, grounded = False, slipping = False}

-- | The launch of a key: a slingshot, or straight up with a superjump (6.3).
launchBy :: Action -> PlayerState -> Maybe (Double -> Vec)
launchBy a p = case a of
  Jump
    | Set.member Back p.held && Set.notMember Forward p.held -> Just (\charge -> backwardsSling *^ launchVelocity charge (negate (lookDir p)))
    | otherwise -> Just (`launchVelocity` lookDir p)
  Crouch -> Just (`launchVelocity` up)
  _other -> Nothing

-- | The ways to get the bhop back off the ground at the end of a GA: a cancel superjump, or a slingshot with a jump
-- of one tick, for which this waits (5.2).
regaining :: Action -> PlayerState -> PlayerState
regaining a p = p{bhopStored = p.bhopStored || p.grounded && a == Crouch && isNothing p.ga, tapping = p.grounded && a == Jump}

-- | Whether jump was held for only a tick, after the events of the launch's tick and of the next.
tapped :: PlayerState -> PlayerState
tapped p = p{bhopStored = p.bhopStored || p.tapping && Set.notMember Jump p.held, tapping = p.tapping && p.boost >= boostTime}

press :: Level -> Action -> PlayerState -> PlayerState
press level a p
  | Just velocity <- launchBy a p, Just g <- p.ga = launch (velocity (chargeOf g.gaTime)) (regaining a p)
  | Just velocity <- launchBy a p, Just (charge, _) <- p.cancelled = let v = velocity charge in launch (withY v.y (cancelKept *^ horizontal v)) (regaining a p)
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

fly :: Level -> Ga -> PlayerState -> PlayerState
fly level g p
  | gaUnseen > sightGrace || g.gaCoast >= gaWindow = p{ga = Nothing}
  | otherwise = p{ga = Just g{gaTime = g.gaTime + tickDt, gaUnseen, gaPull, gaCoast, gaDir, gaCarry}}
  where
    left = g.gaStop - centre p
    gaDir = normOr g.gaDir left
    gaUnseen = if lineOfSight level (eyePos p) g.gaGoal then 0 else g.gaUnseen + tickDt
    easing = (gaSpeed - gaRelease) / gaEase
    gaPull
      | not (pulling g) = 0
      | otherwise = lerp (arrivalSpeed (norm g.gaVel *^ gaDir)) gaSpeed (min 1 (norm left / easing))
    -- It has arrived once its flight, without the motion it carries along, is past the stop,
    -- or as close to it as solids let the player get.
    (gaCoast, gaCarry) = if arrived then (g.gaCoast + tickDt, 0) else (0, g.gaCarry)
    arrived = not (pulling g) || (g.gaPull > 0 && (past || stalled))
    past = dot (left + V3 0 (g.gaCarry * tickDt) 0) g.gaDir <= 0
    stalled = norm left < gaStallRange && g.gaTime > gaBlend && dot p.vel g.gaDir < gaStall

-- | The part of a velocity that GA lets the player keep when it arrives (6.1).
arriving :: Vec -> Vec
arriving v = withY (clampTo gaReleaseSteep v.y) (min 1 (gaRelease / max 1e-9 (norm h)) *^ h)
  where
    h = horizontal v

-- | The speed that GA slows down to on its way, for its velocity.
arrivalSpeed :: Vec -> Double
arrivalSpeed = min (gaRelease + gaReleaseBonus) . norm . arriving

startGa :: Vec -> PlayerState -> PlayerState
startGa crystal p = p{ga = Just started, cooldown = gaCooldown, gaLeft = addUses (-1) p.gaLeft, boost = 0}
  where
    started =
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
    -- How fast the height goes on easing in the next tick.
    motion = p.heightVel * exp (-(crouchEase * tickDt))

-- | Where a GA to a crystal stops (6.1), for the player's 'centre'.
stopFrom :: Vec -> Vec -> Vec
stopFrom from crystal = crystal + max 0 (gaShort - gaCloser * abs away.y) *^ normOr 0 side + V3 0 (gaAbove + gaHigher * max 0 away.y) 0
  where
    away = from - crystal
    side = horizontal away

approach :: Vec -> Vec -> Double -> Vec
approach v target maxDelta
  | m <= maxDelta = target
  | otherwise = v + (maxDelta / m) *^ d
  where
    d = target - v
    m = norm d

-- | The velocity for this tick, from GA, the keys, gravity and friction.
integrate :: PlayerState -> PlayerState
integrate p
  -- A launch starts at its full speed.
  | p.boost >= boostTime = p
  | Just g <- p.ga, pulling g = let v = pulledVelocity g in p{vel = v, ga = Just g{gaVel = v}}
  | Just g <- p.ga, g.gaPull > 0 = p{vel = arriving p.vel}
  -- Once GA no longer pulls, the player runs or falls like at any other time (6.1).
  | p.grounded = p{vel = groundVelocity p}
  | otherwise = p{vel = airVelocity p}

-- | GA gets up to speed along the flight, while the velocity to the side fades out.
pulledVelocity :: Ga -> Vec
pulledVelocity g = speed *^ g.gaDir + fading *^ (g.gaVel - along *^ g.gaDir)
  where
    along = dot g.gaVel g.gaDir
    speed = along + clampTo (gaAccel * tickDt) (g.gaPull - along)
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
-- the air before this tick. Returns whether the player died. After the finish only a fall does.
triggers :: Level -> Capsule -> Bool -> Bool -> PlayerState -> (PlayerState, Bool)
triggers level body onGround landing p
  | p.pos.y < level.abyss = (p, True)
  | isJust p.finishedAt = (withOrbs, False)
  | any (isJust . capsuleContact body) level.killZones = (p, True)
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
    -- Outside the current and the next circle the ground kills, but not while a GA can launch or on a landing jump.
    safe = any (inCircle p.pos) (level.checkpoints !? p.checkpoint) || isJust p.ga || isJust p.cancelled || landing && bhopReady p

-- | Picks up the active orbs that the body touches.
takeOrbs :: Level -> Capsule -> PlayerState -> PlayerState
takeOrbs level body p = foldl' take' p (zip [0 ..] level.orbs)
  where
    take' q (i, o)
      | Set.member i q.collected || not (orbActive p o) || not (capsuleOverlapsSphere body o.orbCentre o.orbRadius) = q
      | o.orbKind == Refresh = taken{gaLeft = addUses 1 q.gaLeft}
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
      , collected = Set.empty
      , finishedAt = if finishing then Just p.ticks else Nothing
      , orbNotice = Nothing
      }
  where
    next = p.checkpoint + 1
    finishing = isLast level next

-- | Whether the feet are in a checkpoint's circle, and not on a roof over it or below it.
inCircle :: Vec -> Checkpoint -> Bool
inCircle feet cp = norm (horizontal d) <= cp.cpRadius && abs d.y < 1
  where
    d = feet - cp.cpCentre

-- | The landing jump (5.2).
landingJump :: PlayerState -> PlayerState -> PlayerState
landingJump before after
  | after.grounded && not before.grounded && bhopReady after = after{vel = withY jumpVelocity after.vel, grounded = False, slipping = False, bhopStored = False, boostKept = False}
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
    , cancelled = mfilter ((> 0) . snd) (fmap (subtract tickDt) <$> p.cancelled)
    , bhopStored = p.bhopStored || p.grounded && isNothing p.ga && isNothing p.cancelled
    , stillFor = if p.slipping && norm p.vel < stillSpeed then p.stillFor + tickDt else 0
    , orbNotice = mfilter ((> 0) . (.noticeLeft)) ((\n -> n{noticeLeft = n.noticeLeft - tickDt}) <$> p.orbNotice)
    }
