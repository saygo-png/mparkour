-- | Every tunable constant of the movement rules (AGENTS.md section 3).
-- Metres, seconds, m/s.
module Mparkour.Config where

-- | Sim ticks per second.
simRate :: Double
simRate = 120

-- | Seconds per tick.
tickDt :: Double
tickDt = 1 / simRate

-- | Milliseconds per tick.
tickMs :: Double
tickMs = 1000 / simRate

-- * Player capsule

playerRadius, standHeight, crouchHeight, eyeBelowTop :: Double
playerRadius = 0.5
standHeight = 1.8
-- Crouching lowers the eyes by 0.44 m. [measured]
crouchHeight = standHeight - 0.44
eyeBelowTop = 0.15

-- * Ground and air movement

runSpeed, crouchSpeed, groundAccel, airAccel, airMaxSpeed :: Double
runSpeed = 5.5
crouchSpeed = 3

-- | How fast the ground velocity approaches the wish (also the friction).
groundAccel = 60

-- | Quake-style air acceleration, only up to 'airMaxSpeed'.
airAccel = 19

airMaxSpeed = 5.5

-- | Air speed above 'airMaxSpeed' drains back at this rate (per second).
airDrain :: Double
airDrain = 2

-- | Walking backwards is this much slower.
backpedalSlowdown :: Double
backpedalSlowdown = 0.1

gravity, jumpVelocity, glideFallSpeed :: Double
gravity = 17.6
jumpVelocity = 5.8

-- | Holding jump in the air eases the fall speed to this.
glideFallSpeed = 2

glideEase :: Double
glideEase = 20

-- | How fast the height eases between standing and crouched (per second). [measured]
crouchEase :: Double
crouchEase = 28

-- * Collision

walkableNormalY :: Double
walkableNormalY = 0.7

-- | Fraction of normal velocity reflected by fast non-ground contacts.
restitution, bounceThreshold :: Double
restitution = 0.3
bounceThreshold = 4

-- | The longest move of one collision sub-step.
maxSubstep :: Double
maxSubstep = 0.2

-- * GA

gaRange, gaSpeed, gaAccel, gaCooldown, gaEase, gaRelease :: Double
gaRange = 30

-- | Flight speed.
gaSpeed = 17

-- | How fast the velocity turns toward the flight direction.
gaAccel = 400

gaCooldown = 1.5

-- | Ease-out: the speed is @min gaSpeed (gaRelease + gaEase * distance left)@,
-- less when it ends steeply ('gaSteepRelease').
-- GA stops @gaRelease / gaEase@ metres short of the crystal. [measured]
gaEase = 2.5

-- | The speed on arrival, where GA stops pulling (the dip). [measured]
gaRelease = 7

-- | GA has arrived this close to its stop. [measured]
gaArrival :: Double
gaArrival = 0.05

-- | The arrival speed of a GA that ends straight up or down, where a level one
-- has 'gaRelease'. A crouch GA ends that way. [measured]
gaSteepRelease :: Double
gaSteepRelease = 5

-- | Near its stop, a GA that closes in slower than this (m/s) has arrived too.
gaStall :: Double
gaStall = 1

-- | A GA this young is still getting up to speed, so stalling doesn't
-- end it yet.
gaSettle :: Double
gaSettle = 0.1

-- | Cosine of the half angle of the facing cone.
facingCosine :: Double
facingCosine = cos (20 * pi / 180)

-- | Charge per second while GA is active.
chargeRate :: Double
chargeRate = 1 / 1.2

-- | Slingshot and superjump launch speeds at empty and full charge.
slingMin, slingMax, superjumpMin, superjumpMax :: Double
slingMin = 11
slingMax = 19
superjumpMin = 9
superjumpMax = 22

-- | A slingshot goes this much higher than the look direction (radians).
slingLift :: Double
slingLift = 30 * pi / 180

-- * Beam and targeting

beamRange, sightGrace :: Double
beamRange = 15

-- | A beam or GA target stays valid this long without line of sight.
sightGrace = 1.5

-- * Drawing

-- | Nothing further than this many metres in front of the camera is drawn. The fog is fully
-- thick there.
fogFar :: Double
fogFar = 120

-- * HUD

-- | How long the "Pick up the orb" notice stays up.
orbNoticeTime :: Double
orbNoticeTime = 3
