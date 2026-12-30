#!optimizeStrict

# Flies the player's Mercy through a list of experiments and logs every flight. Each trial changes one
# thing, to find one rule of the movement. gen.py keeps only the parts between #@ lines that fit the place:
# the map Workshop Expanse, or a wall or a slope that the player aims at, on any map.

globalvar start
# Which way ahead is, in degrees: into the wall, down the slope, or 0. Trials turn and move relative to it.
globalvar front
# Where this trial starts.
globalvar home
#@spot
globalvar spot
globalvar normal
globalvar problem
#@wall
# How high the wall goes, and the height of the flat top on it, or 0.
globalvar tall
globalvar top
#@end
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
# Where JUMP_LOW presses jump, or -1.
globalvar low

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
#@spot
subroutine checkSpot
#@end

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
# Hold the back key, or no key, instead of walking in a direction.
#!define S_KEY 20
#!define KEYS_FREE 21
# The emote in the top slot.
#!define EMOTE 22
# In percent.
#!define GRAVITY 23
# Throw the player where they look, this fast.
#!define PUSH 24
# Hold the player where they are, without speed, and let them go.
#!define HOLD 25
#!define LETGO 26
# The beam.
#!define FIRE 27
#!define FIRE_UP 28
# Move the target so far ahead, into or behind the wall.
#!define HIDE 29
# Press jump once the player falls and is less than this above the ground.
#!define JUMP_LOW 30
# Stand on top of the wall, so far behind its edge. Or be before the edge, so far above it.
#!define ON_TOP 31
#!define EDGE 32

#!define at(left, up, ahead) start + directionFromAngles(front + 90, 0) * (left) + vect(0, up, 0) + directionFromAngles(front, 0) * (ahead)
#!define rayHit(from, to) raycastHitPosition(from, to, null, eventPlayer, false)

# What is held and going on, as one number.
#!define state(p) ((1 if p.getThrottle().z > 0.1 else 0) \
    + (2 if p.isCommunicatingEmote() else 0) \
    + (4 if p.isOnWall() else 0) \
    + (8 if p.isFiringPrimaryFire() else 0) \
    + (16 if p.isHoldingButton(Button.JUMP) else 0) \
    + (32 if p.isHoldingButton(Button.CROUCH) else 0) \
    + (64 if p.isHoldingButton(Button.ABILITY_1) else 0) \
    + (256 if p.isOnGround() else 0) \
    + (512 if p.isUsingAbility1() else 0) \
    + (1024 if p.isCrouching() else 0) \
    + (2048 if p.getAbilityCooldown(Button.ABILITY_1) > 0 else 0))


rule "Set up":
    disableGamemodeCompletion()
    #@expanse
    # The ground at the middle of the map.
    start = raycastHitPosition(vect(0, 50, 0), vect(0, -50, 0), null, null, false)
    #@end
    # Target height, how far ahead it is, how far back the player starts, first and last tick to log (every so many ticks), then the steps.
    trials = [
@TRIALS@
    ]


rule "Player":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition eventPlayer.hasSpawned() == true

    eventPlayer.startForcingHero(Hero.MERCY)
    hudHeader(eventPlayer, "@HINT@", HudPosition.LEFT, 0, Color.WHITE, HudReeval.VISIBILITY_AND_STRING)
    hudHeader(eventPlayer, "Trial {0} of {1}".format(trial + 1, len(trials)) if running else "Not running", HudPosition.LEFT, 1, Color.LIGHT_RED, HudReeval.VISIBILITY_AND_STRING)


rule "Interact":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition running == false
    @Condition eventPlayer.isHoldingButton(Button.INTERACT) == true

    running = true
    trial = 0
    #@expanse
    # No ground there: start where the player is.
    if start.y < -49:
        start = eventPlayer.getPosition()
    #@spot
    problem = null
    spot = rayHit(eventPlayer.getEyePosition(), eventPlayer.getEyePosition() + eventPlayer.getFacingDirection() * 60)
    normal = raycastHitNormal(eventPlayer.getEyePosition(), eventPlayer.getEyePosition() + eventPlayer.getFacingDirection() * 60, null, eventPlayer, false)
    logToInspector("spot {0}{1}{2}".format(spot * 100, normal * 1000, getCurrentMap()))
    checkSpot()
    if problem != null:
        logToInspector("problem {0}".format(problem))
        bigMessage(eventPlayer, problem)
        waitUntil(not eventPlayer.isHoldingButton(Button.INTERACT), 5)
        running = false
        return
    #@end
    destroyAllDummies()
    wait(0.5)
    #@expanse
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, start + vect(0, 0, 20), vect(0, 0, -1))
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, start + vect(0, 0, 30), vect(0, 0, -1))
    #@spot
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, at(0, 3, -3), vect(0, 0, -1))
    #@end
    wait(0.5)
    bots = [p for p in getAllPlayers() if p.isDummy()]
    # Bumping into each other would push the player away.
    getAllPlayers().disablePlayerCollision()
    logToInspector("start {0}".format(start * 100))
    for trial in range(len(trials)):
        #@wall
        # Some trials need a top on the wall.
        if top == 0 and trials[trial][2].y >= ON_TOP:
            continue
        #@end
        fly()
        report()
    eventPlayer.teleport(home)
    logToInspector("end")
    running = false
    # The log file gets its last lines a little later.
    wait(5)
    bigMessage(eventPlayer, "Done. Send me the newest log file.")


def fly():
    steps = trials[trial]
    home = at(0, 0, -1 * steps[0].z)
    places = [at(0, steps[0].x, steps[0].y), start + vect(0, 40, -150)]
    moves = 1
    #@expanse
    bots[1].startForcingPosition(places[1], true)
    #@wall
    home = rayHit(home + vect(0, 1.5, 0), home - vect(0, 5, 0))
    #@slope
    # So high above the slope there.
    places[0] = rayHit(at(0, 11, steps[0].y), at(0, -25, steps[0].y)) + vect(0, steps[0].x, 0)
    #@end
    # On the ground the target falls and settles by itself: held there, it shakes.
    if steps[0].x == 0:
        bots[0].stopForcingPosition()
        bots[0].teleport(places[0] + vect(0, 0.5, 0))
    else:
        bots[0].startForcingPosition(places[0], true)
    # Twice, as the speed from before still carries the player away after the first.
    eventPlayer.teleport(home)
    wait(0.7)
    eventPlayer.teleport(home)
    wait(0.3)
    yaw = 0
    pitch = verticalAngleOfDirection(directionTowards(eventPlayer.getEyePosition(), bots[0].getEyePosition()))
    turn = 0
    tilt = 0
    tap = 0
    low = -1
    looks = []
    eventPlayer.setFacing(directionFromAngles(front + yaw, pitch), Relativity.TO_WORLD)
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
            eventPlayer.setFacing(directionFromAngles(front + yaw, pitch), Relativity.TO_WORLD)
        if low >= 0 and eventPlayer.getVelocity().y < 0 and eventPlayer.getPosition().y - home.y < low:
            low = -1
            eventPlayer.startForcingButton(Button.JUMP)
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
    #@extra
    eventPlayer.stopForcingThrottle()
    eventPlayer.stopForcingButton(Button.PRIMARY_FIRE)
    eventPlayer.stopForcingPosition()
    eventPlayer.setGravity(100)
    if eventPlayer.isCommunicatingEmote():
        eventPlayer.startForcingButton(Button.JUMP)
        wait(0.1)
        eventPlayer.stopForcingButton(Button.JUMP)
        wait(1)
    #@end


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
        eventPlayer.teleport(home + vect(0, steps[next].z, 0))
    elif steps[next].y == TAP:
        tap = steps[next].z
    elif steps[next].y == BOT_LEFT:
        places[moves % 2] = start + vect(steps[next].z, 0, 0)
    elif steps[next].y == BOT_UP:
        places[moves % 2] += vect(0, steps[next].z, 0)
    elif steps[next].y == BOT_FORWARD:
        places[moves % 2] += vect(0, 0, steps[next].z)
        moves++
    #@extra
    elif steps[next].y == S_KEY:
        eventPlayer.startForcingThrottle(0, 0, 1, 1, 0, 0)
    elif steps[next].y == KEYS_FREE:
        eventPlayer.stopForcingThrottle()
    elif steps[next].y == EMOTE:
        eventPlayer.communicate(Comms.EMOTE_UP)
    elif steps[next].y == GRAVITY:
        eventPlayer.setGravity(steps[next].z)
    elif steps[next].y == PUSH:
        eventPlayer.applyImpulse(directionFromAngles(front + yaw, pitch), steps[next].z, Relativity.TO_WORLD, Impulse.CANCEL_CONTRARY_MOTION_XYZ)
    elif steps[next].y == HOLD:
        eventPlayer.startForcingPosition(eventPlayer.getPosition(), false)
    elif steps[next].y == LETGO:
        eventPlayer.stopForcingPosition()
    elif steps[next].y == JUMP_LOW:
        low = steps[next].z
    elif steps[next].y == FIRE:
        eventPlayer.startForcingButton(Button.PRIMARY_FIRE)
    elif steps[next].y == FIRE_UP:
        eventPlayer.stopForcingButton(Button.PRIMARY_FIRE)
    #@wall
    elif steps[next].y == HIDE:
        places[0] = at(0, steps[0].x, steps[next].z)
    elif steps[next].y == ON_TOP:
        eventPlayer.teleport(at(0, top, steps[next].z))
    elif steps[next].y == EDGE:
        eventPlayer.teleport(at(0, top + steps[next].z, -1.5))
    #@end
    elif steps[next].y == RESET:
        eventPlayer.setAbilityCooldown(Button.ABILITY_1, 0)
    else:
        if steps[next].y == PITCH:
            pitch = steps[next].z
        elif steps[next].y == YAW:
            yaw = steps[next].z
        else:
            yaw = horizontalAngleOfDirection(directionTowards(eventPlayer.getEyePosition(), bots[0].getEyePosition())) - front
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


#@wall
# The wall has to be upright, with flat ground before it. Logs its shape, and that of its top.
def checkSpot():
    front = horizontalAngleOfDirection(normal * -1)
    start = rayHit(spot + normal * 0.7, spot + normal * 0.7 - vect(0, 60, 0)) - normal * 0.7
    top = 0
    # How far the wall is at each height.
    for tall in range(1, 13, 0.5):
        next = distance(rayHit(at(0, tall, -1), at(0, tall, 1)), at(0, tall, -1)) - 1
        logToInspector("wall {0} {1}".format(tall, next))
        wait()
        if abs(next) > 0.2:
            break
    # Where the top is, going in from the edge.
    if tall < 12:
        top = rayHit(at(0, tall + 0.4, 0.7), at(0, tall - 2, 0.7)).y - start.y
        for next in range(0.1, 4, 0.3):
            logToInspector("top {0} {1}".format(next, rayHit(at(0, tall + 0.4, next), at(0, tall - 2, next)).y - start.y))
            wait()
        if abs(rayHit(at(0, tall + 0.4, 3), at(0, tall - 2, 3)).y - start.y - top) > 0.2 or tall - top > 1:
            top = 0
    for next in range(1, 14):
        logToInspector("ground {0} {1}".format(next, rayHit(at(0, 1.5, -1 * next), at(0, -5, -1 * next)).y - start.y))
        wait()
    logToInspector("frame {0}{1}".format(start * 100, vect(front, tall, top)))
    if abs(normal.y) > 0.05:
        problem = "That is not an upright wall"
    elif tall < 5:
        problem = "That wall is only {0} m high, it has to be 5 m".format(tall)
    elif distance(at(0, 1.5, -0.5), rayHit(at(0, 1.5, -0.5), at(0, 1.5, -13))) < 12.4:
        problem = "There have to be 13 m of free ground before the wall"
    elif abs(rayHit(at(0, 1.5, -12), at(0, -5, -12)).y - start.y) > 0.6 or abs(rayHit(at(0, 1.5, -6), at(0, -5, -6)).y - start.y) > 0.6:
        problem = "The ground before the wall is not flat enough"
    elif distance(rayHit(at(5, 2, -1), at(5, 2, 1)), at(5, 2, 0)) > 0.2:
        problem = "The wall has to go on for 5 m to the left"
    elif top == 0:
        bigMessage(eventPlayer, "No flat top found on this wall, so its trials are left out")
#@slope
# Logs the slope: how high the ground is before and after the spot, in three lines next to each other.
def checkSpot():
    start = spot
    front = horizontalAngleOfDirection(vect(normal.x, 0, normal.z))
    if normal.y < 0.6 or normal.y > 0.9998:
        problem = "Aim at ground that slopes a bit"
    logToInspector("frame {0}{1}".format(start * 100, vect(front, 0, 0)))
    for tick in range(-60, 61):
        logToInspector("ray {0}{1}".format(tick, vect(
            100 * (rayHit(at(0.5, 5, tick / 10), at(0.5, -8, tick / 10)).y - start.y),
            100 * (rayHit(at(0, 5, tick / 10), at(0, -8, tick / 10)).y - start.y),
            100 * (rayHit(at(-0.5, 5, tick / 10), at(-0.5, -8, tick / 10)).y - start.y))))
        wait()
#@end
