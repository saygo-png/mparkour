{- | The acceptance tests of AGENTS.md section 8: tiny scenes, timestamped
input scripts (the same 'Event' log a replay uses) and an expected outcome.
-}
module Main (main) where

import CourseRuns (sectionRuns)
import Data.List (maximumBy, minimumBy)
import Data.Maybe (isJust, isNothing)
import Data.Ord (comparing)
import Mparkour.Config
import Mparkour.Course (course)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Rotation
import Mparkour.Sim
import Test.Tasty
import Test.Tasty.HUnit
import Text.Printf (printf)

main :: IO ()
main =
  defaultMain $
    testGroup
      "acceptance"
      [ testCase "slingshot_basic" slingshotBasic
      , testCase "slingshot_basic timing window" slingshotWindow
      , testCase "hold_after_launch" cancelOrder
      , testCase "crouch_ga_farther" crouchGaFarther
      , testCase "crouch_window" crouchWindow
      , testCase "uncrouch_ga_up" uncrouchGaUp
      , testCase "camera_end_window" cameraEndWindow
      , testCase "late_sling_gain" lateSlingGain
      , testCase "bunnyhop_speed" bunnyhopSpeed
      , testCase "propjump_height" propjumpHeight
      , testCase "wall_bounce_speed" wallBounceSpeed
      , testCase "collider_matches_model" colliderMatchesModel
      , testCase "no_invisible_walls" noInvisibleWalls
      , testCase "ground_respawns" groundRespawns
      , testCase "old_checkpoints_are_ground" oldCheckpointsAreGround
      , testCase "no_crouch_in_the_air" noCrouchInAir
      , testCase "superjump_vs_upward_sling" superjumpBeatsSling
      , testCase "ga_limit" gaLimit
      , testCase "respawn_key" respawnKey
      , testCase "free_mode_after_finish" freeMode
      , testCase "ga_cancel_bhop" gaCancelBhop
      , testCase "one_bhop_only" oneBhopOnly
      , testCase "jump_before_ga_no_bhop" jumpBeforeGaNoBhop
      , testCase "bhop_reset" bhopReset
      , testCase "air_turn_keeps_speed" airTurnKeepsSpeed
      , testCase "fast_air_turn" fastAirTurn
      , testCase "ga_buffer" gaBuffer
      , testCase "ga_stops_short_with_a_dip" gaStopsShort
      , testCase "bots_have_no_collision" botsNoCollision
      , testCase "no_steering_in_ga" noSteeringInGa
      , testCase "air_control_after_launch" airControlAfterLaunch
      , testCase "replay_is_deterministic" replayDeterministic
      , testGroup
          "view rotations"
          [ testCase "camera_looks_where_the_sim_looks" cameraMatchesSim
          , testCase "from_unit_vectors" fromUnitVectorsTurns
          , testCase "slerp_ends" slerpEnds
          ]
      , testGroup "course sections clear" [testCase ("section " <> show i) (sectionClears i events) | (i, events) <- sectionRuns]
      ]

-- * Scenes and scripts

-- | A scene: solids, bots, and checkpoint circles given by their centres.
scene :: [(Material, Shape)] -> [V3] -> [V3] -> Level
scene solids botList cps =
  mkLevel
    LevelSpec
      { specName = "test"
      , specSolids = solids
      , specBots = botList
      , specCheckpoints = [Checkpoint{cpCentre = c, cpRadius = 3.5, cpGa = Unlimited, cpHint = ""} | c <- cps]
      , specOrbs = []
      , specKillZones = []
      }

floorAt :: Material -> Double -> (Material, Shape)
floorAt m top = (m, Box (v3 0 (top - 1) (-50)) (v3 100 1 100) 0)

-- | An event at a time in ms, looking along -z with the given pitch (degrees).
at :: Double -> EventKind -> Event
at t = lookAt t 0 0

-- | An event with a look direction in degrees.
lookAt :: Double -> Double -> Double -> EventKind -> Event
lookAt t yawDeg pitchDeg = Event t (yawDeg * pi / 180) (pitchDeg * pi / 180)

-- | Milliseconds of a number of ticks.
ticksMs :: Int -> Double
ticksMs n = fromIntegral n * tickMs

run :: Level -> [Event] -> Double -> [PlayerState]
run level events seconds = runLog level (newPlayer level PreferBeam) events (round (seconds * simRate))

runFrom :: Level -> PlayerState -> [Event] -> Double -> [PlayerState]
runFrom level p events seconds = runLog level p events (round (seconds * simRate))

hdist :: V3 -> V3 -> Double
hdist a b = vmag (horizontal (a - b))

assertBool' :: String -> Bool -> Assertion
assertBool' = assertBool

-- * Tests

slingScene :: Level
slingScene = scene [floorAt Ground 0] [v3 3 4 (-16)] [0, v3 0 0 (-34)]

{- | GA to a bot across the ground, jump at t=0.65 s holding GA, glide with
jump held: lands in the next checkpoint circle.
-}
slingScript :: [Event]
slingScript =
  [ lookAt 0 (-10) 5 Look
  , lookAt 10 (-10) 5 (Press GuardianAngel)
  , lookAt 640 0 10 Look
  , lookAt 650 0 10 (Press Jump)
  , lookAt 1100 0 10 (Release GuardianAngel)
  ]

slingshotBasic :: Assertion
slingshotBasic = do
  let states = run slingScene slingScript 4
      final = last states
  assertBool' "GA started" (any (isJust . (.ga)) states)
  assertEqual "deaths" 0 final.deaths
  assertEqual "reached the checkpoint" 1 final.checkpoint

{- | The difficulty of the tech: the share of jump timings, around the
nominal one, that still reach the checkpoint.
-}
slingshotWindow :: Assertion
slingshotWindow = do
  let offsets = [-200, -175 .. 300 :: Double]
      ok o =
        let script = [if e.evKind == Press Jump || e.evTime == 640 then e{evTime = e.evTime + o} else e | e <- slingScript]
         in (last (run slingScene script 4)).checkpoint == 1
      passed = filter ok offsets
  printf "    jump timing that still lands: %s ms (%d of %d)\n" (show passed) (length passed) (length offsets)
  assertBool' "a window wider than 50 ms" (length passed >= 3)

{- | After a slingshot, holding GA keeps the launch speed; releasing it lets
the air drain bring the speed back down. Measured in Overwatch: releasing
cuts nothing by itself, so the order of release and jump no longer matters
(this replaces the spec's cancel_order test).
-}
cancelOrder :: Assertion
cancelOrder = do
  let level = scene [floorAt Stone 0] [v3 0 12 (-10)] [0]
      t = 500
      held = [lookAt 0 0 45 (Press GuardianAngel), lookAt t 0 0 (Press Jump)]
      released = held ++ [lookAt (t + ticksMs 2) 0 0 (Release GuardianAngel)]
      reach events = let s = run level events 3 in maximum [hdist p.pos 0 | p <- s, p.pos.v3y > 0.01 || p.vel.v3y /= 0]
      a = reach held
      b = reach released
  printf "    GA held after the jump: %.1f m, released: %.1f m\n" a b
  assertBool' "holding goes clearly farther" (a > 1.15 * b)

-- | Crouch on the ground and GA in the same tick, before the ground removes the crouch velocity.
crouchGaScene :: Level
crouchGaScene = scene [floorAt Stone 0] [v3 0 6 (-20)] [v3 0 0 0]

-- | Ticks until GA arrives, and the lowest centre height on the way.
flight :: [PlayerState] -> (Int, Double)
flight states =
  ( length [() | p <- states, Just g <- [p.ga], not g.gaCoast]
  , minimum [(centre p).v3y | p <- states, isJust p.ga]
  )

crouchGaFarther :: Assertion
crouchGaFarther = do
  let plain = run crouchGaScene [lookAt 100 0 10 (Press GuardianAngel)] 3
      crouchGa = run crouchGaScene [lookAt 100 0 10 (Press Crouch), lookAt 101 0 10 (Press GuardianAngel)] 3
      (tPlain, lowPlain) = flight plain
      (tCrouch, lowCrouch) = flight crouchGa
  printf "    plain: %d ticks, lowest %.2f m; crouch GA: %d ticks, lowest %.2f m\n" tPlain lowPlain tCrouch lowCrouch
  assertBool' "longer flight" (tCrouch > tPlain)
  assertBool' "flies lower" (lowCrouch < lowPlain - 0.2)

{- | On the ground, crouch then GA after a delay of 0-6 ticks: a lower flight
only when GA starts while the crouch velocity still exists.
-}
crouchWindow :: Assertion
crouchWindow = do
  let level = scene [floorAt Stone 0] [v3 0 6 (-20)] [0]
      -- Crouched, but long after the crouch velocity is gone.
      plainT = withDelay 60
      withDelay d =
        snd (flight (run level [lookAt 100 0 10 (Press Crouch), lookAt (100 + ticksMs d) 0 10 (Press GuardianAngel)] 3))
      results = [(d, withDelay d) | d <- [0 .. 6]]
      extra = [d | (d, low) <- results, low < plainT - 0.1]
  printf "    crouched long before: lowest %.2f m; crouch delay -> lowest: %s\n" plainT (show [(d, fromIntegral (round (l * 100) :: Int) / 100 :: Double) | (d, l) <- results])
  -- Measured: GA reaches full speed within a log sample (gaAccel), so the
  -- crouch velocity is gone before it can bend the flight. What lowers a
  -- crouch GA is the crouched capsule, whatever the delay. The spec's short
  -- window [HYP] needs a labelled crouch-GA clip to settle.
  assertBool' "no window from the crouch velocity" (null extra)

uncrouchGaUp :: Assertion
uncrouchGaUp = do
  let level = scene [floorAt Stone 0] [v3 0 6 (-20)] [0]
      firstGaVy events = head [p.vel.v3y | p <- run level events 1, isJust p.ga]
      plain = firstGaVy [lookAt 200 0 10 (Press GuardianAngel)]
      uncrouch = firstGaVy [lookAt 50 0 10 (Press Crouch), lookAt 200 0 10 (Release Crouch), lookAt 201 0 10 (Press GuardianAngel)]
  printf "    first GA tick vertical velocity: plain %.2f, uncrouch %.2f\n" plain uncrouch
  assertBool' "higher" (uncrouch > plain + 1)

-- | Looking away early in the flight changes nothing; inside the end window it changes the end.
cameraEndWindow :: Assertion
cameraEndWindow = do
  let level = scene [floorAt Stone 0] [v3 0 8 (-25)] [0]
      base = [lookAt 0 0 15 (Press GuardianAngel)]
      arrivalPos events = (.pos) . head $ [p | p <- run level events 3, maybe False (.gaCoast) p.ga]
      plain = arrivalPos base
      early = arrivalPos (base ++ [lookAt 100 70 40 Look, lookAt 200 0 15 Look])
      -- About 5 m before the bot, at 20 m/s.
      late = arrivalPos (base ++ [lookAt 950 70 40 Look])
  printf "    end point moved by: early look %.3f m, late look %.3f m\n" (vmag (early - plain)) (vmag (late - plain))
  assertBool' "early look has no effect" (vmag (early - plain) < 1e-6)
  assertBool' "late look changes the end path" (vmag (late - plain) > 0.2)

-- | Jumping later in the flight launches faster.
lateSlingGain :: Assertion
lateSlingGain = do
  let level = scene [floorAt Stone 0] [v3 0 8 (-25)] [0]
      launchSpeed t = vmag (head [p.vel | p <- run level [lookAt 0 0 15 (Press GuardianAngel), lookAt t 0 15 (Press Jump)] 3, p.launchHeld])
      speeds = [(t, launchSpeed t) | t <- [300, 500, 700, 900, 1100]]
  printf "    jump time (ms) -> launch speed: %s\n" (show [(t, fromIntegral (round (s * 10) :: Int) / 10 :: Double) | (t, s) <- speeds])
  assertBool' "later launches are stronger" (and (zipWith (\(_, a) (_, b) -> b >= a) speeds (drop 1 speeds)))

-- | Walk off a ledge, press and hold jump in the air through the landing.
bunnyhopSpeed :: Assertion
bunnyhopSpeed = do
  let level = scene [floorAt Stone 0, (Stone, Box (v3 0 1 0) (v3 2 1 2) 0)] [] [v3 0 2 0]
      events = [at 0 (Press Forward), at 700 (Press Jump)]
      states = run level events 3
      landing = head [i | (i, (a, b)) <- zip [0 :: Int ..] (zip states (drop 1 states)), a.vel.v3y < 0, b.vel.v3y > 0]
      before = vmag (horizontal (states !! landing).vel)
      after' = vmag (horizontal (states !! (landing + 3)).vel)
      noHop = run level [at 0 (Press Forward)] 2
  printf "    horizontal speed before landing %.2f, after %.2f\n" before after'
  assertBool' "speed kept" (after' >= 0.9 * before)
  assertBool' "without jump held, no hop" (all (\p -> p.vel.v3y <= 0) noHop)

-- | Beam a bot, step behind a wall, GA into the wall, crouch on contact.
propjumpHeight :: Assertion
propjumpHeight = do
  let level =
        scene
          [floorAt Stone 0, (Stone, Box (v3 4 4 (-5)) (v3 2.5 4 0.3) 0)]
          [v3 3 3 (-12)]
          [0]
      events =
        [ lookAt 0 (-14) 6 (Press Beam)
        , lookAt 10 (-23) 0 (Press StrafeRight)
        , lookAt 500 (-23) 0 (Release StrafeRight)
        , lookAt 520 0 0 (Press GuardianAngel)
        , lookAt 1200 0 0 (Press Crouch)
        ]
      states = run level events 3
      onContact = states !! (round (1.19 * simRate) - 1)
      peak = maximum [p.pos.v3y | p <- states]
  assertBool' "beam attached" (isJust (head states).beam)
  assertBool' "pushing into the wall in GA" (isJust onContact.ga && hdist onContact.pos (v3 3 0 (-4.2)) < 1)
  printf "    charge on contact %.2f, peak height %.1f m\n" (maybe 0 (.gaCharge) onContact.ga) peak
  assertBool' "charge > 0 on contact" (maybe 0 (.gaCharge) onContact.ga > 0)
  assertBool' "large vertical gain" (peak > 4)

-- | Hit a wall at 30 degrees at slingshot speed.
wallBounceSpeed :: Assertion
wallBounceSpeed = do
  let level = scene [(Stone, Box (v3 0 5 (-5)) (v3 50 50 0.5) 0)] [] [v3 0 0 10]
      speed = 20
      v = v3 (speed * cos (pi / 6)) 0 (-(speed * sin (pi / 6)))
      -- Held GA after a launch: no air drain, so only the wall changes the speed.
      start = (newPlayer level PreferBeam){pos = v3 0 0 (-3), vel = v, launchHeld = True}
      states = runFrom level start [at 0 (Press Jump)] 0.25
      final = last states
  printf "    speed after the wall %.1f of %.1f\n" (vmag (horizontal final.vel)) speed
  assertBool' "hit the wall" (any (\p -> p.vel.v3z > 0) states || final.pos.v3z > -4)
  assertBool' "speed kept" (vmag (horizontal final.vel) >= 0.7 * speed)

{- | The renderer draws 'polyFaces' of the same polyhedron the physics uses.
Points on the drawn faces are exactly on the collision surface, and a probe
just outside or inside sees the right distance.
-}
colliderMatchesModel :: Assertion
colliderMatchesModel =
  sequence_
    [ do
        assertBool' "face point on the surface" (abs d0 < 1e-9)
        assertBool' "probe outside" (abs (dOut - 0.01) < 1e-9)
        assertBool' "probe inside" (dIn < 0)
    | s <- course.solids
    , face@(a : b : d : _) <- polyFaces s.poly
    , let c = sum face |/ fromIntegral (length face)
          n = vnormalise (vcross (b - a) (d - a))
          (d0, _) = signedDistance s.poly c
          (dOut, _) = signedDistance s.poly (c + 0.01 *| n)
          (dIn, _) = signedDistance s.poly (c - 0.01 *| n)
    ]

{- | Capsules anywhere in the course touch a solid exactly when some point of
the capsule's segment is within the radius of it.
-}
noInvisibleWalls :: Assertion
noInvisibleWalls = do
  let points = [v3 x y z | x <- [-10, -7.5 .. 10], y <- [0.5, 2 .. 24], z <- [-250, -246 .. 10]]
      check feet =
        let a = feet + v3 0 playerRadius 0
            b = feet + v3 0 (standHeight - playerRadius) 0
            touching s = minimum [fst (signedDistance s.poly (a + t *| (b - a))) | t <- [0, 0.02 .. 1]] < playerRadius - 1e-3
            clear s = minimum [fst (signedDistance s.poly (a + t *| (b - a))) | t <- [0, 0.02 .. 1]] > playerRadius + 1e-3
            contact s = isJust (capsuleContact (Capsule a b playerRadius) s.poly)
         in [feet | s <- course.solids, (clear s && contact s) || (touching s && not (contact s))]
      bad = concatMap check points
  printf "    %d capsule positions checked\n" (length points)
  assertEqual "capsule contacts disagree with the exact distance" [] (take 5 bad)

-- | Once you've moved on, standing in an old checkpoint's circle is a death.
oldCheckpointsAreGround :: Assertion
oldCheckpointsAreGround = do
  let level = scene [floorAt Ground 0] [] [0, v3 0 0 (-6), v3 0 0 (-40)]
      states = run level [at 0 (Press Forward), at 1100 (Release Forward), at 1200 (Press Back)] 2.5
      before = [p | p <- states, p.deaths == 0]
  assertBool' "reached the second checkpoint" (any (\p -> p.checkpoint == 1) before)
  assertBool' "died walking back into the first" ((last states).deaths >= 1)
  assertBool' "never died before reaching the old circle" (all (\p -> p.pos.v3z < -2.4) (dropWhile (\p -> p.checkpoint == 0) before))

-- | Crouch does nothing in the air (in GA it superjumps instead).
noCrouchInAir :: Assertion
noCrouchInAir = do
  let level = scene [floorAt Stone 0] [] [0]
      states = run level [at 100 (Press Jump), at 200 (Press Crouch)] 0.4
      atCrouch = states !! 25
  assertBool' "in the air" (not atCrouch.grounded)
  assertBool' "not crouched" (not (any (.crouched) states))

-- | At the same charge, a superjump climbs higher than a slingshot looking straight up.
superjumpBeatsSling :: Assertion
superjumpBeatsSling = do
  let level = scene [floorAt Stone 0] [v3 0 6 (-25)] [0]
      peak t k = maximum [p.pos.v3y | p <- run level [lookAt 0 0 12 (Press GuardianAngel), lookAt t 0 89 k] 4]
      pairs = [(t, peak t (Press Crouch), peak t (Press Jump)) | t <- [200, 600, 1000]]
  printf "    launch time -> superjump / upward sling peak: %s\n" (show [(t, round1 a, round1 b) | (t, a, b) <- pairs])
  -- Measured: about equal in Overwatch; the superjump wins once charged.
  assertBool' "higher when charged" (and [a > b | (t, a, b) <- pairs, t >= 600])
  assertBool' "grows with charge" (and (zipWith (\(_, a, _) (_, b, _) -> b > a) pairs (drop 1 pairs)))
  where
    round1 x = fromIntegral (round (x * 10) :: Int) / 10 :: Double

-- | A one-GA section allows one GA; a refresh orb gives it back.
gaLimit :: Assertion
gaLimit = do
  let mk orbs =
        mkLevel
          LevelSpec
            { specName = "limit"
            , specSolids = [floorAt Stone 0]
            , specBots = [v3 0 4 (-12), v3 0 4 (-40)]
            , specCheckpoints = [Checkpoint{cpCentre = 0, cpRadius = 3.5, cpGa = Uses 1, cpHint = ""}, Checkpoint{cpCentre = v3 0 0 (-500), cpRadius = 3.5, cpGa = Uses 1, cpHint = ""}]
            , specOrbs = orbs
            , specKillZones = []
            }
      -- GA to the first bot, cancel, wait out the cooldown, then try the second.
      script =
        [ lookAt 100 0 8 (Press GuardianAngel)
        , lookAt 600 0 0 (Release GuardianAngel)
        , lookAt 2300 0 3 Look
        , lookAt 2310 0 3 (Press GuardianAngel)
        ]
      gas level = length [() | (a, b) <- let s = run level script 3 in zip s (drop 1 s), isNothing a.ga, isJust b.ga]
      refresh = Orb{orbCentre = v3 0 4 (-9), orbRadius = 1.5, orbKind = Refresh}
  assertEqual "one GA without a refresh" 1 (gas (mk []))
  assertEqual "a second GA after a refresh" 2 (gas (mk [refresh]))

-- | Walking out of the checkpoint circle onto the ground is a death.
groundRespawns :: Assertion
groundRespawns = do
  let level = scene [floorAt Ground 0] [] [0]
      states = run level [at 0 (Press Forward)] 3
  assertBool' "safe inside the circle" (all (\p -> p.deaths == 0) (take 60 states))
  assertBool' "died" ((last states).deaths >= 1)
  assertBool' "never stood outside the circle" (all (\p -> not p.grounded || hdist p.pos 0 <= 3.5) states)

-- | After the finish the ground is safe, deaths stop counting and GA is unlimited.
freeMode :: Assertion
freeMode = do
  let level =
        (scene [floorAt Ground 0] [] [0, v3 0 0 (-6)])
          { checkpoints = [Checkpoint{cpCentre = c, cpRadius = 3.5, cpGa = Uses 1, cpHint = ""} | c <- [0, v3 0 0 (-6)]]
          }
      states = run level [at 0 (Press Forward), at 3500 Respawn] 4
      final = last states
  assertBool' "finished" (isJust final.finishedAt)
  assertBool' "walked far past the finish" (any (\p -> p.grounded && hdist p.pos (v3 0 0 (-6)) > 6) states)
  assertEqual "no deaths" 0 final.deaths
  assertEqual "unlimited GA, also after R" Nothing final.gaLeft

-- | A flat ground route: start circle, a bot ahead, the next circle far away.
bhopScene :: [(Material, Shape)] -> Level
bhopScene extra = scene (floorAt Ground 0 : extra) [v3 0 3 (-16)] [0, v3 0 0 (-80)]

{- | Stand on the start circle for a moment, GA, cancel it, and only press
jump well after the cancel (so it is not a launch), then hold it.
-}
cancelScript :: [Event]
cancelScript = [lookAt 300 0 8 (Press GuardianAngel), lookAt 800 0 8 (Release GuardianAngel), lookAt 1000 0 8 (Press Jump)]

-- | Ticks where a landing turned straight into a jump, after leaving the start circle.
landingJumps :: [PlayerState] -> [Int]
landingJumps states =
  [i | (i, (a, b)) <- zip [0 :: Int ..] (zip states (drop 1 states)), a.pos.v3z < -4, a.vel.v3y < 0, b.vel.v3y > 0, isNothing b.ga]

-- | GA Cancel Bhop: GA, cancel it, hold jump to glide, land: one bhop, no death.
gaCancelBhop :: Assertion
gaCancelBhop = do
  let states = run (bhopScene []) cancelScript 3.5
      hops = landingJumps states
  assertBool' "bhopped on landing" (not (null hops))
  assertEqual "no death on that landing" 0 ((states !! (head hops + 1)).deaths)

-- | Only one: the next landing, jump still held, is a death.
oneBhopOnly :: Assertion
oneBhopOnly = do
  let states = run (bhopScene []) cancelScript 6
  assertEqual "one bhop" 1 (length (landingJumps states))
  assertBool' "the landing after it is a death" ((last states).deaths >= 1)

-- | Jumping off the ground before the GA uses the bhop up.
jumpBeforeGaNoBhop :: Assertion
jumpBeforeGaNoBhop = do
  let states = run (bhopScene []) [lookAt 300 0 8 (Press Jump), lookAt 400 0 8 (Press GuardianAngel), lookAt 800 0 8 (Release GuardianAngel)] 3.5
  assertEqual "no bhop" 0 (length (landingJumps states))
  assertBool' "died on landing" ((last states).deaths >= 1)

{- | Bhop Reset: after the bhop is used, standing on a safe surface (a low
stone slab after the bhop) stores a new one, so walking off its edge with
jump still held and landing on the ground bhops again.
-}
bhopReset :: Assertion
bhopReset = do
  let slab = (Stone, Box (v3 0 0.25 (-21.25)) (v3 3 0.25 1.75) 0)
      events = cancelScript <> [lookAt 1000 0 8 (Press Forward)]
      without = run (bhopScene []) events 6
      with = run (bhopScene [slab]) events 6
      firstDeath ss = length (takeWhile (\p -> p.deaths == 0) ss)
  printf "    bhops without the slab %d (died at tick %d), with it %d (died at tick %d)\n" (length (landingJumps without)) (firstDeath without) (length (landingJumps with)) (firstDeath with)
  assertEqual "the slab stores one more bhop" (length (landingJumps without) + 1) (length (landingJumps with))

{- | Turning in the air at air speed keeps the speed and turns the velocity
(measured), instead of adding speed like Quake air strafing.
-}
airTurnKeepsSpeed :: Assertion
airTurnKeepsSpeed = do
  let start = (newPlayer level PreferBeam){pos = v3 0 50 0, vel = v3 0 0 (-airMaxSpeed)}
      level = scene [] [] [0]
      -- Hold forward while turning 90 degrees left over 0.5 s.
      events = at 0 (Press Forward) : [lookAt t (t / 500 * 90) 0 Look | t <- [10, 20 .. 500]]
      states = runFrom level start events 0.8
      speeds = [vmag (horizontal p.vel) | p <- states]
      final = horizontal (last states).vel
  printf "    horizontal speed: max %.2f, final velocity (%.2f, %.2f)\n" (maximum speeds) final.v3x final.v3z
  assertBool' "never faster than the air speed" (maximum speeds <= airMaxSpeed + 1e-9)
  assertBool' "now moving left" (final.v3x < -0.9 * airMaxSpeed)

{- | Above the air speed, strafing turns the velocity without changing its
size: at 14.3 m/s (GA held, no drain) about 70 deg/s was measured.
-}
fastAirTurn :: Assertion
fastAirTurn = do
  let level = scene [] [] [0]
      start = (newPlayer level PreferBeam){pos = v3 0 50 0, vel = v3 0 0 (-14.3), launchHeld = True}
      final = horizontal (last (runFrom level start [at 0 (Press StrafeLeft)] 0.5)).vel
      turnedDeg = atan2 (-final.v3x) (-final.v3z) * 180 / pi
  printf "    turned %.1f deg in 0.5 s at %.2f m/s\n" turnedDeg (vmag final)
  assertBool' "speed kept" (abs (vmag final - 14.3) < 1e-6)
  assertBool' "about 70 deg/s" (turnedDeg > 25 && turnedDeg < 50)

-- | Respawn (R) goes back to the last checkpoint reached, not the start.
respawnKey :: Assertion
respawnKey = do
  let level = scene [floorAt Ground 0] [] [0, v3 0 0 (-6), v3 0 0 (-40)]
      states = run level [at 0 (Press Forward), at 1000 Respawn] 1.01
      final = last states
  assertEqual "reached the second checkpoint" 1 final.checkpoint
  assertEqual "not a death" 0 final.deaths
  assertBool' "back at it" (hdist final.pos (v3 0 0 (-6)) < 0.2)

-- | GA held with nothing targeted starts the moment the crosshair finds a bot.
gaBuffer :: Assertion
gaBuffer = do
  let level = scene [floorAt Stone 0] [v3 0 5 (-15)] [0]
      states = run level [lookAt 0 90 0 (Press GuardianAngel), lookAt 300 0 15 Look] 1
      started = length (takeWhile (isNothing . (.ga)) states)
  printf "    GA started on tick %d (look at the bot on tick %d)\n" started (round (0.3 * simRate) :: Int)
  assertBool' "nothing before the look" (started >= 36)
  assertBool' "starts on the look" (started <= 37)
  let released = run level [lookAt 0 90 0 (Press GuardianAngel), lookAt 100 90 0 (Release GuardianAngel), lookAt 300 0 15 Look] 1
  assertBool' "not after letting go" (all (isNothing . (.ga)) released)

-- | GA ends near the bot, not in it, and the path curves under it at the end.
gaStopsShort :: Assertion
gaStopsShort = do
  let bot = v3 0 6 (-25)
      level = scene [floorAt Stone 0] [bot] [0]
      states = take 240 (run level [lookAt 0 0 12 (Press GuardianAngel)] 2)
      closest = minimum [vmag (centre p - bot) | p <- states]
      inGa = [p | p <- states, isJust p.ga]
      lowAtEnd = (centre (last inGa)).v3y
  printf "    closest %.2f m from the bot; centre height at the end %.2f (bot %.1f)\n" closest lowAtEnd bot.v3y
  -- Measured: GA eases out and passes about a metre from the target's centre.
  assertBool' "doesn't fly into the bot" (closest > 0.75)
  assertBool' "close to it" (closest < 3)
  assertBool' "ends below the bot (the dip)" (lowAtEnd < bot.v3y - 0.5)

-- | Bots don't block movement or sight: a fast run goes straight through one.
botsNoCollision :: Assertion
botsNoCollision = do
  let level = scene [] [v3 0 1 (-6)] [0]
      start = (newPlayer level PreferBeam){pos = 0, vel = v3 0 5 (-15), launchHeld = True}
      states = runFrom level start [] 0.8
  assertBool' "the level has no bot solids" (null level.solids)
  assertBool' "flew through the bot" (all (\p -> p.vel.v3z == -15) states && any (\p -> p.pos.v3z < -8) states)

-- | Strafing during GA does nothing.
noSteeringInGa :: Assertion
noSteeringInGa = do
  let level = scene [floorAt Stone 0] [v3 0 6 (-25)] [0]
      path events = [p.pos | p <- run level events 1.2, isJust p.ga]
      plain = path [lookAt 0 0 12 (Press GuardianAngel)]
      strafed = path [lookAt 0 0 12 (Press GuardianAngel), lookAt 200 0 12 (Press StrafeRight)]
  assertEqual "same path" plain strafed

-- | After a slingshot, the movement keys steer again.
airControlAfterLaunch :: Assertion
airControlAfterLaunch = do
  let level = scene [floorAt Stone 0] [v3 0 6 (-25)] [0]
      base = [lookAt 0 0 12 (Press GuardianAngel), lookAt 600 0 20 (Press Jump), lookAt 700 0 20 (Release GuardianAngel)]
      sideways events = (last (run level events 1.6)).pos.v3x
      plain = sideways base
      strafed = sideways (base ++ [lookAt 710 0 20 (Press StrafeRight)])
  printf "    sideways drift in 0.9 s of air: %.2f m\n" (strafed - plain)
  assertBool' "steers" (strafed - plain > 2)

replayDeterministic :: Assertion
replayDeterministic = do
  let level = course
      events = slingScript
  assertEqual "same log, same run" (run level events 3) (run level events 3)
  let s = run level events 3
      fastest = minimumBy (comparing (.pos.v3z)) s
      highest = maximumBy (comparing (.pos.v3y)) s
  printf "    on the course: furthest z %.1f, highest y %.1f\n" fastest.pos.v3z highest.pos.v3y

-- * View rotations ("Mparkour.Rotation", used by the renderer)

near :: V3 -> V3 -> Bool
near a b = vmag (a - b) < 1e-9

-- | The camera's forward axis (-z) is the sim's look direction, for any yaw and pitch.
cameraMatchesSim :: Assertion
cameraMatchesSim =
  sequence_
    [ assertBool' (printf "yaw %.1f pitch %.1f" yaw pitch) (near (rotate (look yaw pitch) (v3 0 0 (-1))) (lookDir p))
    | yaw <- [-3, -1.2, 0, 0.4, 2.5]
    , pitch <- [-1.5, -0.3, 0, 0.8, 1.5]
    , let p = (newPlayer course PreferBeam){yaw, pitch}
    ]

fromUnitVectorsTurns :: Assertion
fromUnitVectorsTurns =
  sequence_
    [ assertBool' (show (a, b)) (near (rotate (fromUnitVectors a b) a) b && near (rotate (conjugate (fromUnitVectors a b)) b) a)
    | a <- dirs
    , b <- dirs
    ]
  where
    dirs = map vnormalise [v3 0 1 0, v3 0 (-1) 0, v3 1 0 0, v3 0.3 (-0.2) (-0.9), v3 (-0.3) 0.2 0.9]

slerpEnds :: Assertion
slerpEnds = do
  let a = fromUnitVectors up (vnormalise (v3 1 1 0))
      b = look 1 0.3
      v = v3 0.2 0.5 (-0.7)
  assertBool' "t = 0" (near (rotate (slerp a b 0) v) (rotate a v))
  assertBool' "t = 1" (near (rotate (slerp a b 1) v) (rotate b v))
  -- Halfway turns by half the angle.
  let angle q r = 2 * acos (min 1 (abs (qx q * qx r + qy q * qy r + qz q * qz r + qw q * qw r)))
  assertBool' "halfway" (abs (angle a (slerp a b 0.5) - angle a b / 2) < 1e-9)

-- | A recorded run from a checkpoint reaches the next one without dying.
sectionClears :: Int -> [Event] -> Assertion
sectionClears i events = do
  let start = (newPlayer course PreferBeam){checkpoint = i, pos = (course.checkpoints !! i).cpCentre}
      states = runFrom course start events 8
  assertBool' "reached the next checkpoint" (any (\p -> p.checkpoint == i + 1 && p.deaths == 0) states)
