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
crouchHeight = 1.2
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

-- | Crouch and uncrouch vertical velocities (5.1).
crouchDownVel, crouchUpVel :: Double
crouchDownVel = 6
crouchUpVel = 4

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

-- | Ease-out near the target: speed is @min gaSpeed (gaEase * distance)@.
gaEase = 2.5

-- | Below this eased speed GA stops pulling (the dip).
gaRelease = 7

-- | Cosine of the half angle of the facing cone.
facingCosine :: Double
facingCosine = cos (20 * pi / 180)

-- | End window: near arrival the flight blends toward the camera forward.
endWindowDistance, endWindowMaxBlend :: Double
endWindowDistance = 7
endWindowMaxBlend = 0.4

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

-- * HUD

-- | How long the "Pick up the orb" notice stays up.
orbNoticeTime :: Double
orbNoticeTime = 3
