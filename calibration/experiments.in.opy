#!optimizeStrict

# Flies the player's Mercy through a list of experiments and logs every flight, for the map
# Workshop Expanse. Each trial changes one thing, to find one rule of the movement.

globalvar start
# The bots to fly to, and where they are. Only the first one is near, until a trial moves them.
globalvar bots
globalvar places
globalvar moves
globalvar running
globalvar trials
globalvar trial
globalvar steps
globalvar next
globalvar tick
globalvar yaw
globalvar pitch
globalvar turn
globalvar tilt
globalvar tap
globalvar aimed

# One entry per logged tick: 100 * position, 100 * velocity, then the state.
globalvar positions
globalvar velocities
globalvar states
# Every change of the look: tick, degrees left, degrees down.
globalvar looks
globalvar began

subroutine fly
subroutine step
subroutine report

# What a step of a trial does. A step is vect(tick, what, how much).
#!define GA_DOWN 1
#!define GA_UP 2
#!define JUMP_DOWN 3
#!define JUMP_UP 4
#!define CROUCH_DOWN 5
#!define CROUCH_UP 6
# Look this many degrees down.
#!define PITCH 7
# Look this many degrees left.
#!define YAW 8
# Hold the movement keys this many degrees to the left of the look direction.
#!define WALK 9
#!define STAND 10
# Look at the target.
#!define AIM 11
# Keep turning left, or down, by this many degrees per tick.
#!define TURN 12
#!define TILT 13
# Move this high above the start.
#!define LIFT 14
# GA is ready again.
#!define RESET 15
# Keep tapping jump: down for so many ticks, up for as many.
#!define TAP 16
# Move the bot that hasn't moved for longest: so far left, high and forward of the start.
#!define BOT_LEFT 17
#!define BOT_UP 18
#!define BOT_FORWARD 19

# What is held and going on, as one number.
#!define state(p) ((1 if p.getThrottle().z > 0.1 else 0) \
    + (16 if p.isHoldingButton(Button.JUMP) else 0) \
    + (32 if p.isHoldingButton(Button.CROUCH) else 0) \
    + (64 if p.isHoldingButton(Button.ABILITY_1) else 0) \
    + (256 if p.isOnGround() else 0) \
    + (512 if p.isUsingAbility1() else 0) \
    + (1024 if p.isCrouching() else 0) \
    + (2048 if p.getAbilityCooldown(Button.ABILITY_1) > 0 else 0))


rule "Set up":
    disableGamemodeCompletion()
    # The ground at the middle of the map.
    start = raycastHitPosition(vect(0, 50, 0), vect(0, -50, 0), null, null, false)
    # Target height and distance, first and last tick to log (every so many ticks), then the steps.
    trials = [
@TRIALS@
    ]


rule "Player":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition eventPlayer.hasSpawned() == true

    eventPlayer.startForcingHero(Hero.MERCY)
    hudHeader(eventPlayer, "Press Interact, then don't touch anything for about 3 minutes, even if a flight goes wrong", HudPosition.LEFT, 0, Color.WHITE, HudReeval.VISIBILITY_AND_STRING)
    hudHeader(eventPlayer, "Trial {0} of {1}".format(trial + 1, len(trials)) if running else "Not running", HudPosition.LEFT, 1, Color.LIGHT_RED, HudReeval.VISIBILITY_AND_STRING)


rule "Interact":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition running == false
    @Condition eventPlayer.isHoldingButton(Button.INTERACT) == true

    running = true
    # No ground there: start where the player is.
    if start.y < -49:
        start = eventPlayer.getPosition()
    destroyAllDummies()
    wait(0.5)
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, start + vect(0, 0, 20), vect(0, 0, -1))
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, start + vect(0, 0, 30), vect(0, 0, -1))
    wait(0.5)
    bots = [p for p in getAllPlayers() if p.isDummy()]
    # Bumping into each other would push the player away.
    getAllPlayers().disablePlayerCollision()
    logToInspector("start {0}".format(start * 100))
    for trial in range(len(trials)):
        fly()
        report()
    eventPlayer.teleport(start)
    logToInspector("end")
    running = false
    # The log file gets its last lines a little later.
    wait(5)
    bigMessage(eventPlayer, "Done. Send me the newest log file.")


def fly():
    steps = trials[trial]
    places = [start + vect(0, steps[0].x, steps[0].y), start + vect(0, 40, -150)]
    moves = 1
    bots[1].startForcingPosition(places[1], true)
    # On the ground the target falls and settles by itself: held there, it shakes.
    if steps[0].x == 0:
        bots[0].stopForcingPosition()
        bots[0].teleport(places[0] + vect(0, 0.5, 0))
    else:
        bots[0].startForcingPosition(places[0], true)
    # Twice, as the speed from before still carries the player away after the first.
    eventPlayer.teleport(start)
    wait(0.7)
    eventPlayer.teleport(start)
    wait(0.3)
    yaw = 0
    pitch = verticalAngleOfDirection(directionTowards(eventPlayer.getEyePosition(), bots[0].getEyePosition()))
    turn = 0
    tilt = 0
    tap = 0
    looks = []
    eventPlayer.setFacing(directionFromAngles(yaw, pitch), Relativity.TO_WORLD)
    eventPlayer.setAbilityCooldown(Button.ABILITY_1, 0)
    wait(0.3)
    next = 2
    for tick in range(1, steps[1].y):
        aimed = turn != 0 or tilt != 0
        while steps[next].x == tick:
            step()
            next++
        # Once per tick: Overwatch can lose a second one.
        if aimed:
            yaw += turn
            pitch += tilt
            eventPlayer.setFacing(directionFromAngles(yaw, pitch), Relativity.TO_WORLD)
        if tap != 0 and tick % tap == 0:
            if tick / tap % 2 == 0:
                eventPlayer.startForcingButton(Button.JUMP)
            else:
                eventPlayer.stopForcingButton(Button.JUMP)
        if tick % steps[1].z == 0:
            positions[tick / steps[1].z] = eventPlayer.getPosition() * 100
            velocities[tick / steps[1].z] = eventPlayer.getVelocity() * 100
            states[tick / steps[1].z] = state(eventPlayer)
        if abs(eventPlayer.getHorizontalFacingAngle() - looks.last().y) + abs(eventPlayer.getVerticalFacingAngle() - looks.last().z) > 0.05:
            looks.append(vect(tick, eventPlayer.getHorizontalFacingAngle(), eventPlayer.getVerticalFacingAngle()))
        if tick == steps[1].x:
            began = getTotalTimeElapsed()
        wait()
    began = (getTotalTimeElapsed() - began) * 1000
    eventPlayer.stopForcingButton(Button.ABILITY_1)
    eventPlayer.stopForcingButton(Button.JUMP)
    eventPlayer.stopForcingButton(Button.CROUCH)
    eventPlayer.stopThrottleInDirection()


def step():
    if steps[next].y == GA_DOWN:
        eventPlayer.startForcingButton(Button.ABILITY_1)
    elif steps[next].y == GA_UP:
        eventPlayer.stopForcingButton(Button.ABILITY_1)
    elif steps[next].y == JUMP_DOWN:
        eventPlayer.startForcingButton(Button.JUMP)
    elif steps[next].y == JUMP_UP:
        eventPlayer.stopForcingButton(Button.JUMP)
    elif steps[next].y == CROUCH_DOWN:
        eventPlayer.startForcingButton(Button.CROUCH)
    elif steps[next].y == CROUCH_UP:
        eventPlayer.stopForcingButton(Button.CROUCH)
    elif steps[next].y == WALK:
        eventPlayer.startThrottleInDirection(directionFromAngles(steps[next].z, 0), 1, Relativity.TO_PLAYER, Throttle.REPLACE_EXISTING, ThrottleReeval.NONE)
    elif steps[next].y == STAND:
        eventPlayer.stopThrottleInDirection()
    elif steps[next].y == TURN:
        turn = steps[next].z
    elif steps[next].y == TILT:
        tilt = steps[next].z
    elif steps[next].y == LIFT:
        eventPlayer.teleport(start + vect(0, steps[next].z, 0))
    elif steps[next].y == TAP:
        tap = steps[next].z
    elif steps[next].y == BOT_LEFT:
        places[moves % 2] = start + vect(steps[next].z, 0, 0)
    elif steps[next].y == BOT_UP:
        places[moves % 2] += vect(0, steps[next].z, 0)
    elif steps[next].y == BOT_FORWARD:
        places[moves % 2] += vect(0, 0, steps[next].z)
        moves++
    elif steps[next].y == RESET:
        eventPlayer.setAbilityCooldown(Button.ABILITY_1, 0)
    else:
        if steps[next].y == PITCH:
            pitch = steps[next].z
        elif steps[next].y == YAW:
            yaw = steps[next].z
        else:
            yaw = horizontalAngleOfDirection(directionTowards(eventPlayer.getEyePosition(), bots[0].getEyePosition()))
            pitch = verticalAngleOfDirection(directionTowards(eventPlayer.getEyePosition(), bots[0].getEyePosition()))
        aimed = true


# Logs the flight afterwards, three lines per tick: more get lost.
def report():
    logToInspector("trial {0} {1} {2}".format(trial, bots[0].getPosition() * 100, began))
    for next in range(len(steps)):
        logToInspector("step {0}".format(steps[next]))
        if next % 3 == 2:
            wait()
    for next in range(len(looks)):
        logToInspector("look {0}".format(looks[next]))
        if next % 3 == 2:
            wait()
    for tick in range(steps[1].x, steps[1].y, steps[1].z):
        next = tick / steps[1].z
        logToInspector("s {0}{1}{2}".format(tick * 4096 + states[next], positions[next], velocities[next]))
        if next % 3 == 2:
            wait()
