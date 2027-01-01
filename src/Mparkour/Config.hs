{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}

-- | Every tunable constant of the movement rules (AGENTS.md section 3).
-- Metres, seconds, m/s, all of type Double.
module Mparkour.Config where

default (Double)

-- | Sim ticks per second, and the seconds and milliseconds of one.
simRate = 62.5

tickDt = 1 / simRate

tickMs = 1000 / simRate

-- * Player capsule

playerRadius = 0.5

standHeight = 1.8

-- Crouching lowers the eyes by 0.44 m. [measured]
crouchHeight = standHeight - 0.44

-- The eyes are 1.45 m up. [measured]
eyeBelowTop = 0.35

-- * Ground and air movement

-- | The speed of running, which the keys also reach in the air. [measured]
runSpeed = 5.5

crouchSpeed = 3

-- | How fast the keys change the velocity, and how fast the ground slows the player
-- down. [measured]
groundAccel = 35 * runSpeed

airAccel = 3.5 * runSpeed

friction = 15 * runSpeed

-- | The same as 'airAccel', while the player slides on a slippery surface. [measured]
slipperyAccel = 0.5 * runSpeed

-- | Standing still on a slippery surface for this long (s) bumps the player up, as fast as a jump. [USER]
slipperyPatience = 3

-- | Slower than this counts as standing still: wedged between two slopes, the player still jitters.
stillSpeed = 0.1

-- | How far a player moves in a tick is rounded to this, along each axis. [measured]
moveGrid = 1 / 1024

-- | A falling player lands this far above the ground. [measured]
landingReach = 0.016

-- | Above 'fastSpeed' the ground slows the player down this much more (per second). [measured]
fastFriction = 11

fastSpeed = 6.2

-- | Air speed above 'runSpeed' drains back at this rate (per second). [measured]
airDrain = 0.35 * runSpeed

-- | Walking backwards is this much slower, but not while crouched. [measured]
backpedalSlowdown = 0.1

gravity = 17.5

jumpVelocity = 6

-- | The fastest fall, and the fastest with jump held. The drag that holds the player there
-- grows with the square of the speed. [measured]
fallSpeed = 30

glideFallSpeed = 2

-- | How fast the height eases between standing and crouched (per second). [measured]
crouchEase = 28

-- | GA carries the motion of a crouch in progress along: the body moves this much faster
-- than the height eases, up to a speed. [measured]
gaCarried = 1.145

gaCarryLimit = 3.93

-- * Collision

walkableNormalY = 0.7

-- | Fraction of normal velocity reflected by fast non-ground contacts.
restitution = 0.3

bounceThreshold = 4

-- | The longest move of one collision sub-step.
maxSubstep = 0.2

-- * GA

-- | GA works on targets whose centre is more than 'gaMinRange' away and whose body is within
-- 'gaRange'. [measured]
gaMinRange = 4

gaRange = 30

-- | Flight speed.
gaSpeed = 17

-- | How fast the player gets up to flight speed. [measured]
gaAccel = 850

gaCooldown = 1.5

-- | Ease-out: the speed is @min gaSpeed (gaRelease + gaEase * distance left)@. [measured]
gaEase = 2.5

-- | The speed on arrival, where GA stops pulling (the dip). [measured]
gaRelease = 7

-- | GA stays active this long after it stops pulling. [measured]
gaWindow = 0.35

-- | Velocity to the side of the flight direction is gone after this long. [measured]
gaBlend = 0.2

-- | GA doesn't arrive faster than 'gaRelease' over the ground, this much up or down, and
-- 'gaReleaseBonus' more than 'gaRelease' together. [measured]
gaReleaseSteep = 5

gaReleaseBonus = 1

-- | Where GA stops from a crystal on the player's level: this much before it, and higher. [measured]
gaShort = 3.7

gaAbove = 0.5

-- | GA also arrives when a solid slows it down to this speed so close to its stop.
gaStall = 1

gaStallRange = 2.8

-- | For every metre that the player is above or below the crystal, the stop is this much
-- closer to it. For every metre above it, the stop is also higher. [measured]
gaCloser = 0.5

gaHigher = 0.1

-- | While GA pulls, the feet are pulled up this far, so the player can sink that deep into
-- the ground. [measured]
gaFeetUp = 0.25

-- | How far beside a target's body the player can look and still use it, as with Overwatch's
-- GA sensitivity at 80%. [measured]
facingAngle = 12 * pi / 180

-- | A target's body, as 'playerRadius' balls this much above its crystal: Mercy is 2 m tall. [measured]
bodyHeights = [-0.4, 0.1, 0.6]

-- | GA takes this long to get going, and then charges in that time. [measured]
chargeDelay = 0.027

chargeTime = 1

-- | The speed of a slingshot that looks straight ahead, at no and full charge. [measured]
slingMin = 11

slingMax = 17

-- | How much faster a full charge makes a superjump, and a slingshot that looks straight up
-- or down, than one that looks straight ahead. [measured]
steepBonus = 0.2

-- | The pitch (radians) that counts as straight up or down for a launch. [measured]
steepestPitch = 89 * pi / 180

-- | How much of straight up a launch adds to the look direction, at no and full charge. [measured]
liftMin = 0.5

liftMax = 0.6

-- | A slingshot with the back key held goes the opposite way, this much as fast.
backwardsSling = 0.8

-- | A launch still works this long after GA is let go, and then keeps this much of its speed over
-- the ground. [HYP]
cancelWindow = 0.04

cancelKept = 0.5

-- | A launch keeps its speed for this long while GA is held, and GA counts as in use. [measured]
boostTime = 0.992

-- * Beam and targeting

beamRange = 15

-- | A beam or GA target stays valid this long without line of sight.
sightGrace = 1.5

-- * Falling

-- | A player this far below the lowest checkpoint dies.
fallDepth = 4

-- * Drawing

-- | Nothing further than this in front of the camera is drawn. The fog is fully thick there.
fogFar = 120

-- | How long the "Pick up the orb" notice stays up.
orbNoticeTime = 3
