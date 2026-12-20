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

-- | Quake-style air control: acceleration along the wished direction, only up to 'airMaxSpeed'.
airAccel = 40

airMaxSpeed = 6.5

gravity, jumpVelocity, descentFallSpeed :: Double
gravity = 17.6
jumpVelocity = 5.8

-- | Angelic Descent: holding jump in the air clamps the fall speed.
descentFallSpeed = 2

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

gaRange, gaSpeed, gaAccel, gaCooldown, gaLinger, gaArriveDistance :: Double
gaRange = 30
gaSpeed = 20

{- | High, so GA reaches full speed in a few ticks while still blending from the
velocity the player had.
-}
gaAccel = 140

gaCooldown = 1.5

gaLinger = 0.3

{- | GA stops when the player's centre is this close to the bot's centre, and
then brakes at 'gaStopAccel': it gets close to the bot, never into it.
-}
gaArriveDistance = 3.2

gaStopAccel :: Double
gaStopAccel = 200

{- | The dip at the end of a GA: in the end window the aim point sinks up to
this far below the bot, so the flight curves under it.
-}
gaDip :: Double
gaDip = 1.6

-- | The cone around the crosshair in which a bot counts as faced (cosine of the half angle).
facingCosine :: Double
facingCosine = cos (20 * pi / 180)

{- | End window: in the last 'endWindowDistance' metres before arrival the
flight direction blends toward the camera forward, up to 'endWindowMaxBlend'.
-}
endWindowDistance, endWindowMaxBlend :: Double
endWindowDistance = 7
endWindowMaxBlend = 0.4

-- | Charge per second while GA is active (full after 1 / rate seconds).
chargeRate :: Double
chargeRate = 1 / 1.2

-- | Slingshot and superjump launch speeds at empty and full charge.
slingMin, slingMax, superjumpMin, superjumpMax, superjumpNudge :: Double
slingMin = 13
slingMax = 24
-- A superjump always goes higher than a slingshot looking straight up.
superjumpMin = 15
superjumpMax = 27
superjumpNudge = 3

{- | After a launch, releasing GA within this time cancels the boost, leaving
'boostCancelFactor' of the velocity.
-}
boostTime, boostCancelFactor :: Double
boostTime = 0.25
boostCancelFactor = 0.3

-- | Cancel GA keeps this fraction of the speed along the flight direction, and at least 'cancelMinSpeed'.
cancelFactor, cancelMinSpeed :: Double
cancelFactor = 0.5
cancelMinSpeed = 3

{- | After Cancel GA, a jump or crouch within this time still launches, with
the charge GA had (Cancel GA Slingshot / Superjump). No GA is held, so there
is no boost to cancel. [HYP]
-}
launchGrace :: Double
launchGrace = 0.06

-- * Beam and targeting

beamRange, sightGrace :: Double
beamRange = 15

-- | A beam or latched GA target stays valid this long without line of sight (or, for the beam, range).
sightGrace = 1.5
