-- | Every tunable constant of the movement rules, in one place (AGENTS.md
-- section 3). Distances are in metres, times in seconds, speeds in m/s.
--
-- Most values are starting points: the spec marks them MEASURE or [HYP] until
-- they are calibrated against the original game (section 9).
module Mparkour.Config where

-- | Sim ticks per second. A constant of the game: it never follows the monitor.
simRate :: Double
simRate = 120

-- | Seconds per tick.
tickDt :: Double
tickDt = 1 / simRate

-- | Milliseconds per tick; input event times are in milliseconds.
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

-- | How fast the ground velocity approaches the wished velocity (also the friction).
groundAccel = 60

-- | Quake-style air control: acceleration along the wished direction, only up to 'airMaxSpeed'. [measured]
airAccel = 19

airMaxSpeed = 5.5

-- | On a slippery surface held movement keys keep adding speed (no friction),
-- up to this horizontal speed. Faster than this, they add nothing.
slipperyMaxSpeed :: Double
slipperyMaxSpeed = 12

-- | Horizontal air speed above 'airMaxSpeed' drains back toward it at this
-- rate (per second), except while GA is still held after a launch. [measured]
airDrain :: Double
airDrain = 2

-- | Walking backwards is this much slower; diagonals scale with how far back they point. [measured]
backpedalSlowdown :: Double
backpedalSlowdown = 0.1

gravity, jumpVelocity, glideFallSpeed :: Double
gravity = 17.6
jumpVelocity = 5.8

-- | Glide: holding jump in the air eases the fall speed to this. [measured]
glideFallSpeed = 2

-- | How fast the glide pulls the fall speed to 'glideFallSpeed' (per second). [measured]
glideEase :: Double
glideEase = 20

-- | Crouch press sets @vel.y = min vel.y (-crouchDownVel)@, uncrouch sets
-- @vel.y = max vel.y crouchUpVel@ (5.1).
crouchDownVel, crouchUpVel :: Double
crouchDownVel = 6
crouchUpVel = 4

-- * Collision

-- | A contact normal at least this upward counts as ground.
walkableNormalY :: Double
walkableNormalY = 0.7

-- | Non-ground contacts hit faster than the threshold reflect this fraction of
-- the normal velocity; slower ones and ground contacts zero it.
restitution, bounceThreshold :: Double
restitution = 0.3
bounceThreshold = 4

-- | The longest move of one collision sub-step, well under the capsule radius
-- so nothing tunnels.
maxSubstep :: Double
maxSubstep = 0.2

-- * GA

gaRange, gaSpeed, gaAccel, gaCooldown, gaEase, gaRelease :: Double
gaRange = 30

-- | Flight speed. [measured: 17 m/s]
gaSpeed = 17

-- | How fast the velocity turns toward the flight direction. High: GA is at
-- full speed within a few ticks (one log sample) while still blending from the
-- velocity the player had.
gaAccel = 400

gaCooldown = 1.5

-- | Ease-out near the target: the flight speed is @min gaSpeed (gaEase * distance)@,
-- so it starts slowing about @gaSpeed / gaEase@ metres out. [measured: 2.5/s]
gaEase = 2.5

-- | Once the eased speed falls below this, GA stops pulling: the player keeps
-- their velocity and falls (the dip), still in GA until they land, release or
-- launch. [measured: about 7 m/s]
gaRelease = 7

-- | The cone around the crosshair in which a crystal counts as faced (cosine of the half angle).
facingCosine :: Double
facingCosine = cos (20 * pi / 180)

-- | End window: in the last 'endWindowDistance' metres before arrival the
-- flight direction blends toward the camera forward, up to 'endWindowMaxBlend'.
endWindowDistance, endWindowMaxBlend :: Double
endWindowDistance = 7
endWindowMaxBlend = 0.4

-- | Charge per second while GA is active (full after 1 / rate seconds).
chargeRate :: Double
chargeRate = 1 / 1.2

-- | Slingshot and superjump launch speeds at empty and full charge.
slingMin, slingMax, superjumpMin, superjumpMax :: Double
slingMin = 11
slingMax = 19
superjumpMin = 9
superjumpMax = 22

-- | A slingshot goes this much higher than the look direction (radians),
-- capped at straight up. [measured: about 30 degrees]
slingLift :: Double
slingLift = 30 * pi / 180

-- | After Cancel GA, a jump or crouch within this time still launches, with
-- the charge GA had (Cancel GA Slingshot / Superjump). [HYP]
launchGrace :: Double
launchGrace = 0.06

-- * Beam and targeting

beamRange, sightGrace :: Double
beamRange = 15

-- | A beam or latched GA target stays valid this long without line of sight (or, for the beam, range).
sightGrace = 1.5

-- * HUD

-- | How long the "Pick up the orb" notice stays up after it resets you.
orbNoticeTime :: Double
orbNoticeTime = 3
