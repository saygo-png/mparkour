#!optimizeStrict

# Measures the surface the player aims at, on any map: its shape, by casting rays down onto it, and
# how the player's Mercy moves on it.

globalvar spot
globalvar downhill
globalvar running
globalvar phase
globalvar trials
globalvar trial
globalvar place
globalvar push
globalvar keys
globalvar row
globalvar column
globalvar tick
globalvar hits
# When Valkyrie was last used.
globalvar flown

# One entry per logged tick: 100 * position, 100 * velocity, then the state.
globalvar positions
globalvar velocities
globalvar states

subroutine scan
subroutine cast
subroutine fly

#!define state(p) ((1 if p.isOnGround() else 0) \
    + (2 if p.isOnWall() else 0) \
    + (4 if p.isCrouching() else 0) \
    + (8 if p.isJumping() else 0) \
    + (16 if p.isHoldingButton(Button.JUMP) else 0) \
    + (32 if p.isHoldingButton(Button.CROUCH) else 0) \
    + (64 if magnitude(p.getThrottle()) > 0.1 else 0))

#!define aimedAt(p) raycastHitPosition(p.getEyePosition(), p.getEyePosition() + p.getFacingDirection() * 60, null, p, false)
# So many degrees to the left of downhill.
#!define heading(angle) directionFromAngles(horizontalAngleOfDirection(downhill) + (angle), 0)


rule "Set up":
    disableGamemodeCompletion()
    # Each trial: where it starts (left, above, downhill of the spot), then the push (degrees left of
    # downhill, speed) and the last tick, then the keys (walk so many degrees left of downhill,
    # or -1; press jump and crouch at these ticks, or -1), then the gravity in percent and how many ticks
    # are between two logged ones.
    trials = [
@TRIALS@
    ]


rule "Player":
    @Event eachPlayer
    @Condition eventPlayer.hasSpawned() == true

    eventPlayer.startForcingHero(Hero.MERCY)
    hudHeader(eventPlayer, "Fly with Valkyrie, it is always ready. Aim the ball at a slippery surface and press Interact, then don't touch anything for about a minute", HudPosition.LEFT, 0, Color.WHITE, HudReeval.VISIBILITY_AND_STRING)
    hudHeader(eventPlayer, "{0} {1}".format(phase, trial + 1) if running else "Not running", HudPosition.LEFT, 1, Color.LIGHT_RED, HudReeval.VISIBILITY_AND_STRING)
    createEffect(eventPlayer, Effect.SPHERE, Color.AQUA, spot if running else aimedAt(eventPlayer), 0.1, EffectReeval.VISIBILITY_POSITION_AND_RADIUS)


rule "Valkyrie is always ready":
    @Event eachPlayer
    @Condition running == false
    @Condition eventPlayer.hasSpawned() == true
    @Condition eventPlayer.getUltCharge() < 100

    flown = getTotalTimeElapsed()
    eventPlayer.setUltCharge(100)
    wait(0.25)
    if ruleCondition:
        loop()


rule "Interact":
    @Event eachPlayer
    @Condition running == false
    @Condition eventPlayer.isHoldingButton(Button.INTERACT) == true

    spot = aimedAt(eventPlayer)
    downhill = raycastHitNormal(eventPlayer.getEyePosition(), eventPlayer.getEyePosition() + eventPlayer.getFacingDirection() * 60, null, eventPlayer, false)
    logToInspector("spot {0}{1}{2}".format(spot * 100, downhill * 1000, getCurrentMap()))
    # On a flat surface, downhill is where the player looks.
    downhill = vect(downhill.x, 0, downhill.z)
    if magnitude(downhill) < 0.02:
        downhill = eventPlayer.getFacingDirection()
    logToInspector("downhill {0}".format(horizontalAngleOfDirection(downhill)))
    running = true
    trial = 0
    phase = "Scan"
    eventPlayer.startForcingPosition(spot + vect(0, 1, 0), false)
    scan()
    # Valkyrie, up to 15 s long, would change how the player moves.
    phase = "Waiting for Valkyrie to end before trial"
    waitUntil(getTotalTimeElapsed() > flown + 17, 20)
    eventPlayer.stopForcingPosition()
    phase = "Trial"
    for trial in range(len(trials)):
        fly()
    eventPlayer.teleport(spot + vect(0, 1, 0))
    logToInspector("end")
    # The log file gets its last lines a little later.
    wait(5)
    running = false
    bigMessage(eventPlayer, "Done. Send me the newest log file.")


# A grid of rays from above, 10 cm apart: height over the spot and the slope of what they hit.
def scan():
    for row in range(-15, 16):
        for column in range(-15, 16, 3):
            hits = []
            cast()
            column++
            cast()
            column++
            cast()
            column -= 2
            logToInspector("ray {0}{1}{2}{3}".format((row + 15) * 100 + column + 15, hits[0], hits[1], hits[2]))
            wait()


def cast():
    place = spot + vect(column * 0.1, 0, row * 0.1)
    push = raycastHitNormal(place + vect(0, 1.5, 0), place - vect(0, 2.5, 0), null, eventPlayer, false)
    hits.append(vect(100 * (raycastHitPosition(place + vect(0, 1.5, 0), place - vect(0, 2.5, 0), null, eventPlayer, false).y - spot.y), 1000 * push.x, 1000 * push.z))


def fly():
    place = spot + heading(90) * trials[trial][0].x + heading(0) * trials[trial][0].z + vect(0, trials[trial][0].y, 0)
    push = trials[trial][1]
    keys = trials[trial][2]
    positions = []
    velocities = []
    states = []
    eventPlayer.setFacing(heading(0), Relativity.TO_WORLD)
    # Held there until the speed from before is gone.
    eventPlayer.teleport(place)
    eventPlayer.startForcingPosition(place, false)
    wait(0.5)
    eventPlayer.setGravity(trials[trial][3].x)
    eventPlayer.stopForcingPosition()
    if keys.x >= 0:
        eventPlayer.startThrottleInDirection(heading(keys.x), 1, Relativity.TO_WORLD, Throttle.REPLACE_EXISTING, ThrottleReeval.NONE)
    for tick in range(0, push.z):
        if tick == 7 and push.y > 0:
            eventPlayer.applyImpulse(heading(push.x), push.y, Relativity.TO_WORLD, Impulse.CANCEL_CONTRARY_MOTION)
        if tick == keys.y:
            eventPlayer.startForcingButton(Button.JUMP)
        if tick == keys.y + 30:
            eventPlayer.stopForcingButton(Button.JUMP)
        if tick == keys.z:
            eventPlayer.startForcingButton(Button.CROUCH)
        if tick % trials[trial][3].y == 0:
            positions.append((eventPlayer.getPosition() - spot) * 100)
            velocities.append(eventPlayer.getVelocity() * 100)
            states.append(state(eventPlayer))
        wait()
    eventPlayer.stopForcingButton(Button.JUMP)
    eventPlayer.stopForcingButton(Button.CROUCH)
    eventPlayer.stopThrottleInDirection()
    eventPlayer.setGravity(100)
    # Logged afterwards, three lines per tick: more get lost.
    logToInspector("trial {0}{1}{2}".format(trial, push, keys))
    for tick in range(len(positions)):
        logToInspector("s {0}{1}{2}".format(tick * trials[trial][3].y / 2 * 1024 + states[tick], positions[tick], velocities[tick]))
        if tick % 3 == 2:
            wait()
