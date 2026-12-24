#!optimizeStrict

# The Overwatch side of calibration/README.md, for the map Workshop Expanse: a Mercy bot at a
# known spot in the air above flat ground, and a log of everything the player does while recording.
# workshop.txt is this file compiled with OverPy (https://github.com/Zezombye/overpy).

globalvar start
globalvar bot
# How far above the ground the bot is.
globalvar height

playervar rec
playervar run

# Three samples (a, b, c): 100 * position, velocity and look direction, then (time in ms, state, 0).
playervar posA
playervar velA
playervar lookA
playervar infoA
playervar posB
playervar velB
playervar lookB
playervar infoB
playervar posC
playervar velC
playervar lookC
playervar infoC

subroutine setUp

# What is held and going on, as one number.
#!define state() ((1 if eventPlayer.getThrottle().z > 0.1 else 0) \
    + (2 if eventPlayer.getThrottle().x > 0.1 else 0) \
    + (4 if eventPlayer.getThrottle().z < -0.1 else 0) \
    + (8 if eventPlayer.getThrottle().x < -0.1 else 0) \
    + (16 if eventPlayer.isHoldingButton(Button.JUMP) else 0) \
    + (32 if eventPlayer.isHoldingButton(Button.CROUCH) else 0) \
    + (64 if eventPlayer.isHoldingButton(Button.ABILITY_1) else 0) \
    + (128 if eventPlayer.isHoldingButton(Button.PRIMARY_FIRE) else 0) \
    + (256 if eventPlayer.isOnGround() else 0) \
    + (512 if eventPlayer.isUsingAbility1() else 0) \
    + (1024 if eventPlayer.isCrouching() else 0) \
    + (2048 if eventPlayer.isFiringPrimaryFire() else 0))


rule "Set up":
    disableGamemodeCompletion()
    height = 10
    # The ground at the middle of the map.
    start = raycastHitPosition(vect(0, 50, 0), vect(0, -50, 0), null, null, false)


rule "Player":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition eventPlayer.hasSpawned() == true

    eventPlayer.startForcingHero(Hero.MERCY)
    hudHeader(eventPlayer, "Interact: record | Reload: back to the start | Crouch + Reload: make this spot the start | Crouch + Interact: bot height", HudPosition.LEFT, 0, Color.WHITE, HudReeval.VISIBILITY_AND_STRING)
    hudHeader(eventPlayer, "RECORDING {0}".format(eventPlayer.run) if eventPlayer.rec else "Not recording", HudPosition.LEFT, 1, Color.LIGHT_RED, HudReeval.VISIBILITY_AND_STRING)
    hudHeader(eventPlayer, "You {0} | Bot {1}, {2} m up".format(eventPlayer.getPosition(), bot.getPosition(), height), HudPosition.LEFT, 2, Color.WHITE, HudReeval.VISIBILITY_AND_STRING)
    wait(1)
    # No ground there: start where the player spawned.
    if start.y < -49:
        start = eventPlayer.getPosition()
    setUp()


rule "Reload":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition eventPlayer.isHoldingButton(Button.RELOAD) == true

    if eventPlayer.isHoldingButton(Button.CROUCH):
        start = eventPlayer.getPosition()
    setUp()


# The player at the start, the bot 20 m ahead of them (along z) and held in place.
def setUp():
    destroyAllDummies()
    eventPlayer.teleport(start)
    eventPlayer.setFacing(vect(0, 0, 1), Relativity.TO_WORLD)
    # Bumping into the bot would push both of them away.
    eventPlayer.disablePlayerCollision()
    wait(0.25)
    createDummy(Hero.MERCY, eventPlayer.getTeam(), -1, start + vect(0, 0, 20), vect(0, 0, -1))
    wait(0.25)
    bot = [p for p in getAllPlayers() if p.isDummy()][0]
    bot.startForcingPosition(start + vect(0, height, 20), true)
    wait(0.25)


rule "Interact":
    @Event eachPlayer
    @Condition eventPlayer.isDummy() == false
    @Condition eventPlayer.isHoldingButton(Button.INTERACT) == true

    # Crouch + Interact moves the bot instead: 10, 15, 0 and 5 m up, in turn.
    if eventPlayer.isHoldingButton(Button.CROUCH) and not eventPlayer.rec:
        height = (height + 5) % 20
        return

    eventPlayer.rec = not eventPlayer.rec
    if eventPlayer.rec:
        eventPlayer.run++
        logToInspector("scene {0} {1} {2}".format(eventPlayer.run, start * 100, bot.getPosition() * 100))
        # The ground around the start and the bot, to see that it is flat.
        logToInspector("ground {0} {1} {2}".format(
            raycastHitPosition(start + vect(20, 30, 0), start + vect(20, -30, 0), null, null, false) * 100,
            raycastHitPosition(start + vect(-20, 30, 0), start + vect(-20, -30, 0), null, null, false) * 100,
            raycastHitPosition(start + vect(0, 30, -20), start + vect(0, -30, -20), null, null, false) * 100))
        logToInspector("ground {0} {1} {2}".format(
            raycastHitPosition(start + vect(20, 30, 40), start + vect(20, -30, 40), null, null, false) * 100,
            raycastHitPosition(start + vect(-20, 30, 40), start + vect(-20, -30, 40), null, null, false) * 100,
            raycastHitPosition(start + vect(0, 30, 40), start + vect(0, -30, 40), null, null, false) * 100))


rule "Log while recording":
    @Event eachPlayer
    @Condition eventPlayer.rec == true

    while eventPlayer.rec:
        eventPlayer.posA = eventPlayer.getPosition() * 100
        eventPlayer.velA = eventPlayer.getVelocity() * 100
        eventPlayer.lookA = eventPlayer.getFacingDirection() * 100
        eventPlayer.infoA = vect(getTotalTimeElapsed() * 1000, state(), 0)
        wait()
        eventPlayer.posB = eventPlayer.getPosition() * 100
        eventPlayer.velB = eventPlayer.getVelocity() * 100
        eventPlayer.lookB = eventPlayer.getFacingDirection() * 100
        eventPlayer.infoB = vect(getTotalTimeElapsed() * 1000, state(), 0)
        wait()
        eventPlayer.posC = eventPlayer.getPosition() * 100
        eventPlayer.velC = eventPlayer.getVelocity() * 100
        eventPlayer.lookC = eventPlayer.getFacingDirection() * 100
        eventPlayer.infoC = vect(getTotalTimeElapsed() * 1000, state(), 0)
        # Standing still isn't worth the space in the log.
        if eventPlayer.posA != eventPlayer.posC or eventPlayer.lookA != eventPlayer.lookC or eventPlayer.infoA.y != eventPlayer.infoC.y or eventPlayer.velA != eventPlayer.velC:
            logToInspector("s {0}{1}{2}".format(eventPlayer.infoA, eventPlayer.posA, "{0}{1}".format(eventPlayer.velA, eventPlayer.lookA)))
            logToInspector("s {0}{1}{2}".format(eventPlayer.infoB, eventPlayer.posB, "{0}{1}".format(eventPlayer.velB, eventPlayer.lookB)))
            logToInspector("s {0}{1}{2}".format(eventPlayer.infoC, eventPlayer.posC, "{0}{1}".format(eventPlayer.velC, eventPlayer.lookC)))
        wait()
