{- | Every tunable constant of the movement rules, in one place (AGENTS.md
section 3). Distances are in metres, times in seconds, speeds in m/s.

Most values are starting points: the spec marks them MEASURE or [HYP] until
they are calibrated against the original game (section 9).
-}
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

{- | Horizontal air speed above 'airMaxSpeed' drains back toward it at this
rate (per second), except while GA is still held after a launch. [measured]
-}
airDrain :: Double
airDrain = 2

-- | Walking backwards is this much slower; diagonals scale with how far back they point. [measured]
backpedalSlowdown :: Double
backpedalSlowdown = 0.1

gravity, jumpVelocity, descentFallSpeed :: Double
gravity = 17.6
jumpVelocity = 5.8

-- | Angelic Descent: holding jump in the air eases the fall speed to this. [measured]
descentFallSpeed = 2

-- | How fast Angelic Descent pulls the fall speed to 'descentFallSpeed' (per second). [measured]
descentEase :: Double
descentEase = 20

{- | Crouch press sets @vel.y = min vel.y (-crouchDownVel)@, uncrouch sets
@vel.y = max vel.y crouchUpVel@ (5.1).
-}
crouchDownVel, crouchUpVel :: Double
crouchDownVel = 6
crouchUpVel = 4

-- * Collision

-- | A contact normal at least this upward counts as ground.
walkableNormalY :: Double
walkableNormalY = 0.7

{- | Non-ground contacts hit faster than the threshold reflect this fraction of
the normal velocity; slower ones and ground contacts zero it.
-}
restitution, bounceThreshold :: Double
restitution = 0.3
bounceThreshold = 4

{- | The longest move of one collision sub-step, well under the capsule radius
so nothing tunnels.
-}
maxSubstep :: Double
maxSubstep = 0.2

-- * Guardian Angel

{- | The shape of the GA flight (6.1). The level carries one ('Mparkour.Level.gaCurve'),
so the game's tuning panel can change it live; a replay needs the same values.
-}
data GaCurve = GaCurve
  { gcSpeed :: Double
  -- ^ Flight speed (m/s). [measured: 17 m/s]
  , gcAccel :: Double
  {- ^ How fast the velocity turns toward the flight direction (m/s²). High: GA
  is at full speed within a few ticks (one log sample) while still blending
  from the velocity the player had.
  -}
  , gcEndWindow :: Double
  -- ^ Distance from the bot where the end window starts (m).
  , gcEndBlend :: Double
  -- ^ How far the direction blends toward the camera forward at the end (0-1).
  , gcEase :: Double
  {- ^ Ease-out: the speed is at most this times the distance left (1/s), so
  it starts slowing about @gcSpeed / gcEase@ metres out. [measured: 2.5/s]
  -}
  , gcRelease :: Double
  {- ^ Below this eased speed GA stops pulling: the player keeps their velocity
  and falls (the dip), still in GA until they land, release or launch (m/s).
  [measured: about 7 m/s]
  -}
  }
  deriving stock (Show, Read, Eq)

defaultGaCurve :: GaCurve
defaultGaCurve = GaCurve{gcSpeed = 17.0, gcAccel = 400.0, gcEndWindow = 7.0, gcEndBlend = 0.4, gcEase = 2.5, gcRelease = 7.0}

gaRange, gaCooldown :: Double
gaRange = 30
gaCooldown = 1.5

-- | The cone around the crosshair in which a bot counts as faced (cosine of the half angle).
facingCosine :: Double
facingCosine = cos (20 * pi / 180)

-- | Charge per second while GA is active (full after 1 / rate seconds).
chargeRate :: Double
chargeRate = 1 / 1.2

-- | Slingshot and superjump launch speeds at empty and full charge.
slingMin, slingMax, superjumpMin, superjumpMax :: Double
slingMin = 11
slingMax = 19
superjumpMin = 9
superjumpMax = 22

{- | A slingshot goes this much higher than the look direction (radians),
capped at straight up. [measured: about 30 degrees]
-}
slingLift :: Double
slingLift = 30 * pi / 180

{- | After Cancel GA, a jump or crouch within this time still launches, with
the charge GA had (Cancel GA Slingshot / Superjump). [HYP]
-}
launchGrace :: Double
launchGrace = 0.06

-- * Beam and targeting

beamRange, sightGrace :: Double
beamRange = 15

-- | A beam or latched GA target stays valid this long without line of sight (or, for the beam, range).
sightGrace = 1.5
