-- | The acceptance tests of AGENTS.md section 8: tiny scenes, input scripts and an expected outcome.
module Main (main) where

import Control.Monad (forM_, void)
import CourseRuns (sectionRuns)
import Data.List (group, isInfixOf, isPrefixOf, isSuffixOf, maximumBy, minimumBy)
import Data.Maybe (fromJust, isJust, isNothing, listToMaybe)
import Data.Ord (comparing)
import Mparkour.Bindings
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Infinite
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Reach
import Mparkour.Scheme (builtIn, roles)
import Mparkour.Sim
import System.Directory (listDirectory)
import System.Random (mkStdGen)
import Test.Tasty
import Test.Tasty.HUnit
import Text.Printf (printf)

-- | Scenes run one after another; the slow capsule checks run in slices on the other cores.
--
-- Course tests use web/maps/test-course.map, which must not change (its recorded
-- runs in test/CourseRuns.hs would break). The other maps are only checked to load.
main :: IO ()
main = do
  course <- loadMap "web/maps/test-course.map"
  gameMaps <- map ("web/maps/" <>) . filter (".map" `isSuffixOf`) <$> listDirectory "web/maps"
  defaultMain $
    testGroup
      "acceptance"
      [ testGroup "game maps load" [testCase path (void (loadMap path)) | path <- gameMaps]
      , testCase "a map's difficulty" $ do
          source <- readFile "web/maps/test-course.map"
          let rated d = unlines [if "\"difficulty\"" `isPrefixOf` l then "\"difficulty\" " <> show d else l | l <- lines source]
              read' = either (const "error") (maybe "none" difficultyName . (.difficulty)) . parseMap . rated
          map read' ["", "low intermediate", "Super Expert", "Eazy"] @?= ["none", "Low Intermediate", "Super Expert", "error"]
      , testGroup "bindings" bindingTests
      , testGroup "colorschemes" [testCase name (length s @?= length roles) | (name, s) <- builtIn]
      , sequentialTestGroup "scenes" AllFinish (scenes course)
      , testCase "a crooked wand's tip aims at the target" crookedAim
      , testCase "rain lands on top" rainLandsOnTop
      , testGroup "infinite mode" infiniteTests
      , testGroup "no_invisible_walls" [testCaseInfo ("x = " <> show x) (noInvisibleWalls course x) | x <- [-10, -7.5 .. 10]]
      ]

loadMap :: FilePath -> IO Level
loadMap path = either (assertFailure . ((path <> ": ") <>)) pure . parseMap =<< readFile path

bindingTests :: [TestTree]
bindingTests =
  [ testCase "any of a command's keys holds it" $
      map (heldCommands (bind (Act Jump) ["KeyV"] defaultBindings)) [["Space"], ["Space", "KeyV"], ["KeyV"], []] @?= [[Act Jump], [Act Jump], [Act Jump], []]
  , testCase "a chord needs all of its keys, in any order" $
      map (heldCommands defaultBindings) [["KeyE", "ShiftLeft", "KeyF"], ["KeyE", "KeyF"]] @?= [[Act GA, RestartRun], []]
  , testCase "shared keys are found" $
      map (isShared (bind (Act Crouch) ["Space"] defaultBindings)) [["Space"], ["KeyC"]] @?= [True, False]
  , testCase "names" $ do
      map (`shortNames` defaultBindings) [Act GA, RestartRun, Act Beam, BackToCheckpoint] @?= ["Shift", "Shift + F + E", "Left click", "R"]
      map chordName [["ControlLeft", "ArrowUp"], ["Mouse4"], ["Digit1"]] @?= ["L Control + ArrowUp", "Mouse4", "1"]
  ]

scenes :: Level -> [TestTree]
scenes course =
  [ testCase "slingshot_basic" slingshotBasic
  , testCase "slingshot_basic timing window" slingshotWindow
  , testCase "hold_after_launch" cancelOrder
  , testCase "crouch_moves_nothing" crouchMovesNothing
  , testCase "crouch_ga_matches_overwatch" crouchGaMatches
  , testCase "crouch_window" crouchWindow
  , testCase "reverse_crouch_ga" reverseCrouchGa
  , testCase "crouch_ga_under_doorframe" crouchGaDoorframe
  , testCase "camera_end_window" cameraEndWindow
  , testCase "late_sling_gain" lateSlingGain
  , testCase "bunnyhop_speed" bunnyhopSpeed
  , testCase "propjump_height" propjumpHeight
  , testCase "wall_bounce_speed" wallBounceSpeed
  , testCase "collider_matches_model" (colliderMatchesModel course)
  , testCase "ground_respawns" groundRespawns
  , testCase "old_checkpoints_are_ground" oldCheckpointsAreGround
  , testCase "obstacles_are_ground" obstaclesAreGround
  , testCase "no_slide_on_an_edge" noSlideOnEdge
  , testCase "no_slide_on_a_slope" noSlideOnSlope
  , testCase "slippery_is_safe" slipperyIsSafe
  , testCase "slippery_keeps_sideways_speed" slipperyKeepsSpeed
  , testCase "no_crouch_in_the_air" noCrouchInAir
  , testCase "no_superjump_after_releasing_ga" noSuperjumpAfterRelease
  , testCase "superjump_vs_upward_sling" superjumpBeatsSling
  , testCase "ga_limit" gaLimit
  , testCase "checkpoint_resets_cooldown" checkpointResetsCooldown
  , testCase "respawn_key" respawnKey
  , testCase "free_mode_after_finish" freeMode
  , testCase "free_mode_crystals" freeModeCrystals
  , testCase "required_orb_resets" requiredOrbResets
  , testCase "ga_cancel_bhop" gaCancelBhop
  , testCase "one_bhop_only" oneBhopOnly
  , testCase "jump_before_ga_no_bhop" jumpBeforeGaNoBhop
  , testCase "bhop_reset" bhopReset
  , testCase "ga_touching_ground_is_safe" gaTouchingGroundIsSafe
  , testCase "air_turn_keeps_speed" airTurnKeepsSpeed
  , testCase "fast_air_turn" fastAirTurn
  , testCase "ga_buffer" gaBuffer
  , testCase "ga_held_through_a_launch" gaHeldThroughLaunch
  , testCase "ga_stops_where_overwatch_does" gaStopsShort
  , testCase "launch_speeds_match_overwatch" launchSpeeds
  , testCase "glide_catches_a_fast_fall" glideCatchesFall
  , testCase "crystals_have_no_collision" crystalsNoCollision
  , testCase "one_crystal_moves" oneCrystalMoves
  , testCase "each_player_has_a_crystal" eachPlayerHasACrystal
  , testCase "ga_keeps_its_goal" gaKeepsItsGoal
  , testCase "beam_follows_crystal" beamFollowsCrystal
  , testCase "beam_timer_runs_on" beamTimerRunsOn
  , testCase "no_steering_in_ga" noSteeringInGa
  , testCase "air_control_after_launch" airControlAfterLaunch
  , testCase "replay_is_deterministic" (replayDeterministic course)
  , testCase "timer_resets_on_first_section" timerResetsOnFirstSection
  , testGroup
      "view rotations"
      [ testCase "camera_looks_where_the_sim_looks" (cameraMatchesSim course)
      , testCase "from_unit_vectors" fromUnitVectorsTurns
      ]
  , testGroup
      "map files"
      [ testCase "brush_planes_make_the_box" mapBrushBox
      , testCase "map_entities" mapEntities
      , testCase "valve_220_faces" mapValve
      , testCase "map_errors_say_where" mapErrors
      ]
  , testGroup "course sections clear" [testCase ("section " <> show i) (sectionClears course i events) | (i, events) <- sectionRuns]
  ]

infiniteTests :: [TestTree]
infiniteTests =
  [testCase ("the sim can do what the checker says, course " <> show seed) (infiniteCourse seed) | seed <- [1 .. 8]]
    ++ [testCase ("nothing appears in sight, course " <> show seed) (appearsInFog seed) | seed <- [1 .. 8]]
    ++ [ testCase "an easy section is possible" $ assertBool "" (possible [] (V3 0 0 (-25)))
       , testCase "the checkpoint is too far" $ assertBool "" (not (possible [] (V3 0 0 (-200))))
       , testCase "the wall is too high" $ assertBool "" (not (possible [box (V3 0 20 (-19)) (V3 100 20 1)] (V3 0 0 (-25))))
       , testCase "the wall hides the crystal" $ assertBool "" (not (possible [box (V3 0 2 (-5)) (V3 10 2 1)] (V3 0 0 (-25))))
       , testCase "the crystal is out of range" $ assertBool "" (isNothing (solve [] (Slack 0 0) Section{from = 0, crystal = V3 0 5 (-40), to = goal (V3 0 0 (-50))}))
       ]
  where
    possible solids to = isJust (solve (map obstacle solids) (Slack 0 0) Section{from = 0, crystal = V3 0 5 (-14), to = goal to})
    goal c = Checkpoint{cpCentre = c, cpRadius = 3, cpGa = Uses 1, cpHint = ""}

-- | Plays the checker's way through every section of an infinite course, also with the
-- launch off by as much as it says it may be.
infiniteCourse :: Int -> Assertion
infiniteCourse seed = mapM_ section [0 .. 24]
  where
    courses = iterate extend (newInfinite 0 (mkStdGen seed))
    section n = do
      -- With the solids of the three that come after it, too.
      let course = courses !! (n + 4)
          stage = course.latest !! 3
          solids = concatMap (\s -> s.platform <> s.blocks) course.latest
          start = (newPlayer course.level){checkpoint = n, pos = stage.section.from}
          clears launch = case script solids stage.section launch of
            Nothing -> False
            Just events -> any ((> n) . (.checkpoint)) (takeWhile ((== 0) . (.deaths)) (runFrom course.level start events 12))
      assertBool ("section " <> show n <> ": " <> show stage.launch) (all clears (stage.launch : offBy stage.slack stage.launch))

-- | Goes along an infinite course and looks at what gets added to it. The corners of a
-- 21:9 screen show 2.4 times as far as the fog reaches.
appearsInFog :: Int -> Assertion
appearsInFog seed = go (0 :: Int) 0 (iterate (keepAhead 0) (inFront (newInfinite 0 (mkStdGen seed))) !! 30)
  where
    go 30 _ _ = pure ()
    go n player i
      | norm (goal - player) < 1 = go (n + 1) goal i
      | otherwise = do
          assertBool ("the next 4 sections are there, at section " <> show n) (length i.level.checkpoints > n + 5)
          assertBool ("nothing appears in sight, at section " <> show n) (all (> 2.4 * fogFar) distances)
          go n next longer
      where
        goal = (i.level.checkpoints !! (n + 1)).cpCentre
        next = player + normalize (goal - player)
        longer = keepAhead next i
        distances =
          [fst (signedDistance s.poly next) | s <- new (.solids)]
            <> [norm (c.crystalPos - next) | c <- new (.crystals)]
            <> [norm (c.cpCentre - next) - c.cpRadius | c <- new (.checkpoints)]
        new :: (Level -> [a]) -> [a]
        new things = drop (length (things i.level)) (things longer.level)

-- * Scenes and scripts

-- | A scene: solids, the crystal's places in the first section (it moves to the
-- next at every refresh orb), and checkpoint circles given by their centres.
scene :: [(Material, Poly)] -> [Vec] -> [Vec] -> Level
scene solids crystalList cps =
  Level
    { levelName = "test"
    , description = ""
    , difficulty = Nothing
    , solids = [Solid{material, poly} | (material, poly) <- solids]
    , crystals = [Crystal c (Turn 0 i) | (i, c) <- zip [0 ..] crystalList]
    , checkpoints = [Checkpoint{cpCentre = c, cpRadius = 3.5, cpGa = Unlimited, cpHint = ""} | c <- cps]
    , orbs = []
    , killZones = []
    , gaCurve = defaultGaCurve
    }

-- | A scene whose whole floor is one checkpoint circle, so it is safe everywhere.
safeScene :: [(Material, Poly)] -> [Vec] -> [Vec] -> Level
safeScene solids crystalList cps =
  (scene solids crystalList cps){checkpoints = [Checkpoint{cpCentre = c, cpRadius = 1000, cpGa = Unlimited, cpHint = ""} | c <- cps]}

-- | A box: centre and half extents.
box :: Vec -> Vec -> Poly
box middle half = brush middle half []

-- | A ramp in the same box: low at -z, rising to full height at +z.
ramp :: Vec -> Vec -> Poly
ramp middle half = brush middle half [normalize (V3 0 half.z (-half.y))]

-- | A box around a centre, cut through it by planes that face these ways.
brush :: Vec -> Vec -> [Vec] -> Poly
brush middle half cuts = fromJust (brushPoly ([Plane n (dot n middle + dot (abs n) half) | n <- sides <> map negate sides] <> [Plane n (dot n middle) | n <- cuts]))
  where
    sides = [V3 1 0 0, up, V3 0 0 1]

floorAt :: Material -> Double -> (Material, Poly)
floorAt m top = (m, box (V3 0 (top - 1) (-50)) (V3 100 1 100))

at :: Double -> EventKind -> Event
at t = lookAt t 0 0

lookAt :: Double -> Double -> Double -> EventKind -> Event
lookAt t yawDeg pitchDeg = Event t (yawDeg * pi / 180) (pitchDeg * pi / 180)

ticksMs :: Int -> Double
ticksMs n = fromIntegral n * tickMs

run :: Level -> [Event] -> Double -> [PlayerState]
run level = runFrom level (newPlayer level)

runFrom :: Level -> PlayerState -> [Event] -> Double -> [PlayerState]
runFrom level p events seconds = runLog level p events (round (seconds * simRate))

hdist :: Vec -> Vec -> Double
hdist a b = norm (horizontal (a - b))

-- * Tests

slingScene :: Level
slingScene = scene [floorAt Ground 0] [V3 3 4 (-16)] [0, V3 0 0 (-34)]

-- | GA to a crystal, jump at t=0.65 s holding GA, glide: lands in the next circle.
slingScript :: [Event]
slingScript =
  [ lookAt 0 (-10) 5 Look
  , lookAt 10 (-10) 5 (Press GA)
  , lookAt 640 0 10 Look
  , lookAt 650 0 10 (Press Jump)
  , lookAt 1100 0 10 (Release GA)
  ]

slingshotBasic :: Assertion
slingshotBasic = do
  let states = run slingScene slingScript 4
      final = last states
  assertBool "GA started" (any (isJust . (.ga)) states)
  assertEqual "deaths" 0 final.deaths
  assertEqual "reached the checkpoint" 1 final.checkpoint

-- | The share of jump timings around the nominal one that still reach the checkpoint.
slingshotWindow :: Assertion
slingshotWindow = do
  let offsets = [-200, -175 .. 300 :: Double]
      ok o =
        let script = [if e.evKind == Press Jump || e.evTime == 640 then e{evTime = e.evTime + o} else e | e <- slingScript]
         in (last (run slingScene script 4)).checkpoint == 1
      passed = filter ok offsets
  printf "    jump timing that still lands: %s ms (%d of %d)\n" (show passed) (length passed) (length offsets)
  assertBool "a window wider than 50 ms" (length passed >= 3)

-- | After a slingshot, holding GA keeps the launch speed; releasing lets the air drain act.
cancelOrder :: Assertion
cancelOrder = do
  let level = safeScene [floorAt Ground 0] [V3 0 12 (-10)] [0]
      t = 500
      held = [lookAt 0 0 45 (Press GA), lookAt t 0 0 (Press Jump)]
      released = held ++ [lookAt (t + ticksMs 2) 0 0 (Release GA)]
      reach events = let s = run level events 3 in maximum [hdist p.pos 0 | p <- s, p.pos.y > 0.01 || p.vel.y /= 0]
      a = reach held
      b = reach released
  printf "    GA held after the jump: %.1f m, released: %.1f m\n" a b
  assertBool "holding goes clearly farther" (a > 1.15 * b)

-- | The spot of the Workshop log: GA stops 8.35 m away and 0.5 m up.
crouchGaScene :: [(Material, Poly)] -> Level
crouchGaScene extra = safeScene (floorAt Ground 0 : extra) [V3 0 (standHeight / 2) (-12.05)] [0]

-- | GA at 1.5 s, with crouch pressed or released some time before it.
plainGa :: [Event]
plainGa = [lookAt 1500 0 3 (Press GA)]

crouchGa, reverseGa :: Double -> [Event]
crouchGa gap = [lookAt (1500 - gap) 0 3 (Press Crouch), lookAt 1500 0 3 (Press GA), lookAt 1600 0 3 (Release Crouch)]
reverseGa gap = [lookAt 500 0 3 (Press Crouch), lookAt (1500 - gap) 0 3 (Release Crouch), lookAt 1500 0 3 (Press GA)]

-- | The heights of the feet while GA pulls, and the highest point afterwards.
gaHeights :: [Event] -> ([Double], Double)
gaHeights events = ([p.pos.y | p <- states, Just g <- [p.ga], not g.gaCoast], maximum (map (.pos.y) states))
  where
    states = run (crouchGaScene []) events 4

crouchMovesNothing :: Assertion
crouchMovesNothing = do
  let states = drop 10 (run (crouchGaScene []) [at 500 (Press Crouch), at 1000 (Release Crouch)] 2)
      eyes = [(eyePos p).y | p <- states]
  assertBool "the feet stay put" (all (\p -> norm p.pos < 1e-3 && norm p.vel < 1e-6) states)
  assertBool "the eyes ease down 0.44 m" (abs (maximum eyes - minimum eyes - 0.44) < 0.01)
  assertBool "and back up" (abs (last eyes - head eyes) < 0.01)

-- | Logged: a plain GA climbs steadily to 0.51 m. A crouch GA stays on the
-- floor for about 0.4 s, then pops up to 1.14-1.24 m whatever the timing.
crouchGaMatches :: Assertion
crouchGaMatches = do
  let (plain, plainPeak) = gaHeights plainGa
      (crouch, crouchPeak) = gaHeights (crouchGa 48)
      peaks = [snd (gaHeights (crouchGa gap)) | gap <- [16, 24 .. 56]]
      after s hs = hs !! round (s * simRate :: Double)
  printf "    at 0.35 s: plain %.2f m, crouch %.2f m; peak: plain %.2f m, crouch %.2f m (%.2f-%.2f over the timing window)\n" (after 0.35 plain) (after 0.35 crouch) plainPeak crouchPeak (minimum peaks) (maximum peaks)
  assertBool "plain climbs" (after 0.35 plain > 0.25 && abs (plainPeak - 0.51) < 0.05)
  assertBool "crouch skims the floor" (after 0.35 crouch < 0.05)
  assertBool "crouch pops up at the end" (all (\peak -> abs (peak - 1.19) < 0.15) (crouchPeak : peaks))

-- | Only a fresh crouch bends the flight: from a settled one GA flies like a plain GA.
crouchWindow :: Assertion
crouchWindow = do
  let (plain, _) = gaHeights plainGa
      bend gap = maximum (zipWith (\a b -> abs (a - b)) plain (fst (gaHeights (crouchGa gap))))
      bends = [(gap, bend gap) | gap <- [0, 16, 48, 100, 200, 900]]
  printf "    crouch this long before GA (ms) -> how far the flight bends (m): %s\n" (unwords [printf "%.0f:%.2f" g b | (g, b) <- bends] :: String)
  assertBool "together bends it" (all ((> 0.2) . snd) (take 3 bends))
  assertBool "less and less" (and (zipWith (>=) (map snd (drop 2 bends)) (map snd (drop 3 bends))))
  assertBool "a settled crouch does nothing" (bend 900 < 0.01)

-- | Standing up into GA flies higher, then drops steeply.
reverseCrouchGa :: Assertion
reverseCrouchGa = do
  let (plain, _) = gaHeights plainGa
      (reverse', _) = gaHeights (reverseGa 48)
  printf "    highest while flying: plain %.2f m, reverse %.2f m\n" (maximum plain) (maximum reverse')
  assertBool "higher" (maximum reverse' > maximum plain + 0.2)

-- | A low beam across the way stops a plain GA and lets a crouch GA through.
crouchGaDoorframe :: Assertion
crouchGaDoorframe = do
  let frame = (Ground, box (V3 0 2.7 (-4)) (V3 5 1.2 0.2))
      farthest events = maximum [-p.pos.z | p <- run (crouchGaScene [frame]) events 4]
  assertBool "plain is blocked" (farthest plainGa < 4)
  assertBool "crouch passes" (farthest (crouchGa 48) > 7)

-- | The camera does nothing while GA pulls. After that, holding forward turns
-- the flight toward the camera, and only sideways: looking up as well changes
-- nothing.
cameraEndWindow :: Assertion
cameraEndWindow = do
  let level = safeScene [floorAt Ground 0] [V3 0 8 (-25)] [0]
      flight looks = [p | p <- run level ([at 0 (Press Forward), lookAt 0 0 15 (Press GA)] ++ looks) 4, isJust p.ga]
      plain = flight []
      pulling = length (takeWhile (maybe False (not . (.gaCoast)) . (.ga)) plain)
      late = fromIntegral pulling * tickDt * 1000
      sideways = flight [lookAt late 90 15 Look]
      upToo = flight [lookAt late 90 70 Look]
      during = flight [lookAt 100 90 70 Look, lookAt (late - 20) 0 15 Look]
      end = (.pos) . last
  printf "    end point moved sideways by %.2f m\n" (abs (end sideways - end plain).x)
  assertBool "GA stops pulling before it ends" (pulling > 0 && pulling < length plain)
  assertBool "no effect while GA pulls" (norm (end during - end plain) < 1e-6)
  assertBool "a late look turns the flight" (abs (end sideways - end plain).x > 1)
  assertBool "never up or down" (map (.pos.y) sideways == map (.pos.y) plain)
  assertBool "pitch does nothing" (map (.pos) upToo == map (.pos) sideways)

-- | Jumping later in the flight launches faster.
lateSlingGain :: Assertion
lateSlingGain = do
  let level = safeScene [floorAt Ground 0] [V3 0 8 (-25)] [0]
      launchSpeed t = norm (head [p.vel | p <- run level [lookAt 0 0 15 (Press GA), lookAt t 0 15 (Press Jump)] 3, p.boost > 0])
      speeds = [(t, launchSpeed t) | t <- [300, 500, 700, 900, 1100]]
  printf "    jump time (ms) -> launch speed: %s\n" (show [(t, fromIntegral (round (s * 10) :: Int) / 10 :: Double) | (t, s) <- speeds])
  assertBool "later launches are stronger" (and (zipWith (\(_, a) (_, b) -> b >= a) speeds (drop 1 speeds)))

-- | Walk off a ledge, press and hold jump in the air through the landing.
bunnyhopSpeed :: Assertion
bunnyhopSpeed = do
  let level = safeScene [floorAt Ground 0, (Ground, box (V3 0 1 0) (V3 2 1 2))] [] [V3 0 2 0]
      events = [at 0 (Press Forward), at 700 (Press Jump)]
      states = run level events 3
      landing = head [i | (i, (a, b)) <- zip [0 :: Int ..] (zip states (drop 1 states)), a.vel.y < 0, b.vel.y > 0]
      before = norm (horizontal (states !! landing).vel)
      after' = norm (horizontal (states !! (landing + 3)).vel)
      noHop = run level [at 0 (Press Forward)] 2
  printf "    horizontal speed before landing %.2f, after %.2f\n" before after'
  assertBool "speed kept" (after' >= 0.9 * before)
  assertBool "without jump held, no hop" (all (\p -> p.vel.y <= 0) noHop)

-- | Beam a crystal, step behind a wall, GA into the wall, crouch on contact.
propjumpHeight :: Assertion
propjumpHeight = do
  let level =
        safeScene
          [floorAt Ground 0, (Ground, box (V3 4 4 (-5)) (V3 2.5 4 0.3))]
          [V3 3 3 (-12)]
          [0]
      events =
        [ lookAt 0 (-14) 6 (Press Beam)
        , lookAt 10 (-23) 0 (Press StrafeRight)
        , lookAt 500 (-23) 0 (Release StrafeRight)
        , lookAt 520 0 0 (Press GA)
        , lookAt 1200 0 0 (Press Crouch)
        ]
      states = run level events 3
      onContact = states !! (round (1.19 * simRate) - 1)
      peak = maximum [p.pos.y | p <- states]
  assertBool "beam attached" (isJust (head states).beam)
  assertBool "pushing into the wall in GA" (isJust onContact.ga && hdist onContact.pos (V3 3 0 (-4.2)) < 1)
  printf "    charge on contact %.2f, peak height %.1f m\n" (maybe 0 (chargeOf . (.gaTime)) onContact.ga) peak
  assertBool "charge > 0 on contact" (maybe 0 (chargeOf . (.gaTime)) onContact.ga > 0)
  assertBool "large vertical gain" (peak > 4)

-- | Hit a wall at 30 degrees at slingshot speed.
wallBounceSpeed :: Assertion
wallBounceSpeed = do
  let level = scene [(Ground, box (V3 0 5 (-5)) (V3 50 50 0.5))] [] [V3 0 0 10]
      speed = 20
      v = V3 (speed * cos (pi / 6)) 0 (-(speed * sin (pi / 6)))
      start = (newPlayer level){pos = V3 0 0 (-3), vel = v, boost = boostTime}
      states = runFrom level start [at 0 (Press Jump), at 0 (Press GA)] 0.25
      final = last states
  printf "    speed after the wall %.1f of %.1f\n" (norm (horizontal final.vel)) speed
  assertBool "hit the wall" (any (\p -> p.vel.z > 0) states || final.pos.z > -4)
  assertBool "speed kept" (norm (horizontal final.vel) >= 0.7 * speed)

-- | Points on the drawn 'polyFaces' are on the collision surface.
colliderMatchesModel :: Level -> Assertion
colliderMatchesModel course =
  sequence_
    [ do
        assertBool "face point on the surface" (abs d0 < 1e-9)
        assertBool "probe outside" (abs (dOut - 0.01) < 1e-9)
        assertBool "probe inside" (dIn < 0)
    | s <- course.solids
    , face@(a : b : d : _) <- polyFaces s.poly
    , let c = sum face ^/ fromIntegral (length face)
          n = normalize (cross (b - a) (d - a))
          (d0, _) = signedDistance s.poly c
          (dOut, _) = signedDistance s.poly (c + 0.01 *^ n)
          (dIn, _) = signedDistance s.poly (c - 0.01 *^ n)
    ]

-- | A capsule touches a solid exactly when its segment is within the radius. Checks one x.
noInvisibleWalls :: Level -> Double -> IO String
noInvisibleWalls course x = do
  let points = [V3 x y z | y <- [0.5, 2 .. 24], z <- [-250, -246 .. 10]]
      check feet =
        let a = feet + V3 0 playerRadius 0
            b = feet + V3 0 (standHeight - playerRadius) 0
            touching s = minimum [fst (signedDistance s.poly (a + t *^ (b - a))) | t <- [0, 0.02 .. 1]] < playerRadius - 1e-3
            clear s = minimum [fst (signedDistance s.poly (a + t *^ (b - a))) | t <- [0, 0.02 .. 1]] > playerRadius + 1e-3
            contact s = isJust (capsuleContact (Capsule a b playerRadius) s.poly)
         in [feet | s <- course.solids, (clear s && contact s) || (touching s && not (contact s))]
      bad = concatMap check points
  assertEqual "capsule contacts disagree with the exact distance" [] (take 5 bad)
  pure (show (length points) <> " capsule positions checked")

-- | Once you've moved on, standing in an old checkpoint's circle is a death.
oldCheckpointsAreGround :: Assertion
oldCheckpointsAreGround = do
  let level = scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-40)]
      states = run level [at 0 (Press Forward), at 1100 (Release Forward), at 1200 (Press Back)] 2.5
      before = [p | p <- states, p.deaths == 0]
  assertBool "reached the second checkpoint" (any (\p -> p.checkpoint == 1) before)
  assertBool "died walking back into the first" ((last states).deaths >= 1)
  assertBool "never died before reaching the old circle" (all (\p -> p.pos.z < -2.4) (dropWhile (\p -> p.checkpoint == 0) before))

-- | Standing on top of a ground obstacle outside the circles is a death too.
obstaclesAreGround :: Assertion
obstaclesAreGround = do
  let level = scene [floorAt Ground 0, (Ground, box (V3 0 1 (-10)) (V3 2 1 2))] [] [0]
      start = (newPlayer level){pos = V3 0 2.5 (-10)}
      states = runFrom level start [] 1
  assertEqual "died on the obstacle" 1 (last states).deaths

-- | Standing still with the feet over a box's edge: nothing moves you (a slanted edge normal mustn't nudge it).
noSlideOnEdge :: Assertion
noSlideOnEdge = do
  let level = safeScene [floorAt Ground 0, (Ground, box (V3 0 1 (-10)) (V3 2 1 2))] [] [0]
      -- Edge at x = 2; the feet are 0.3 m past it.
      start = (newPlayer level){pos = V3 2.3 2.5 (-10)}
      states = runFrom level start [] 10
      settled = states !! round simRate
      final = last states
  printf "    after 1 s: x %.6f; after 10 s: x %.6f\n" settled.pos.x final.pos.x
  assertBool "standing on the edge" (final.grounded && final.pos.y > 1.5)
  assertBool "not sliding" (hdist final.pos settled.pos < 1e-9)

rainLandsOnTop :: Assertion
rainLandsOnTop = do
  let heights poly = [fst <$> topAt x 1 poly | x <- [-3, 0, 3]]
  heights (box (V3 0 1 0) (V3 2 1 2)) @?= [Nothing, Just 2, Nothing]
  let onRamp = topAt 0 1 (ramp (V3 0 1 0) (V3 2 1 2))
  assertBool (show onRamp) (any (\(height, facing) -> abs (height - 1.5) < 1e-6 && facing.y > 0 && facing.z < 0) onRamp)

-- | Standing still on a slope: no slide either.
noSlideOnSlope :: Assertion
noSlideOnSlope = do
  let level = safeScene [floorAt Ground 0, (Ground, ramp (V3 0 0.75 (-10)) (V3 3 0.75 2))] [] [0]
      start = (newPlayer level){pos = V3 0 2 (-10)}
      states = runFrom level start [] 10
      settled = states !! round simRate
      final = last states
  printf "    on the ramp at height %.3f; moved %.2g m in 9 s\n" final.pos.y (norm (final.pos - settled.pos))
  assertBool "on the ramp" (final.grounded && final.pos.y > 0.3)
  assertBool "not sliding" (norm (final.pos - settled.pos) < 1e-9)

-- | A slippery top is safe and you can stand on it, but not jump.
slipperyIsSafe :: Assertion
slipperyIsSafe = do
  let level = scene [floorAt Ground 0, (Slippery, box (V3 0 1 (-10)) (V3 2 1 2))] [] [0]
      start = (newPlayer level){pos = V3 0 2.5 (-10)}
      states = runFrom level start [at 1000 (Press Jump), at 1100 (Release Jump), at 1500 (Press Crouch)] 3
      final = last states
  assertEqual "no death" 0 final.deaths
  assertBool "on top, held up" (final.slipping && not final.grounded && abs (final.pos.y - 2) < 1e-3)
  assertBool "still in place" (hdist final.pos (V3 0 0 (-10)) < 1e-9)
  assertBool "no jump" (all (\p -> p.pos.y < 2.01) (drop (round simRate) states))
  assertBool "no crouch" (not final.crouched)

-- | On a slippery top a little sideways speed carries you off; on ground it stops at once.
slipperyKeepsSpeed :: Assertion
slipperyKeepsSpeed = do
  let top m = safeScene [floorAt Ground 0, (m, box (V3 0 1 (-10)) (V3 0.6 1 3))] [] [0]
      ride m =
        let level = top m
         in last (runFrom level (newPlayer level){pos = V3 0 2 (-10), vel = V3 1 0 0} [] 3)
      slipped = ride Slippery
      stuck = ride Ground
  printf "    after 3 s: slippery x %.2f, y %.2f; ground x %.2f\n" slipped.pos.x slipped.pos.y stuck.pos.x
  assertBool "slid off and fell" (slipped.pos.x > 1 && slipped.pos.y < 0.1)
  assertBool "ground stops you" (stuck.pos.x < 0.1)

-- | Crouch does nothing in the air (in GA it superjumps instead).
noCrouchInAir :: Assertion
noCrouchInAir = do
  let level = safeScene [floorAt Ground 0] [] [0]
      states = run level [at 100 (Press Jump), at 200 (Press Crouch)] 0.4
      atCrouch = states !! round (0.21 * simRate)
  assertBool "in the air" (not atCrouch.grounded)
  assertBool "not crouched" (not (any (.crouched) states))

-- | Releasing GA ends it: a crouch right after must not superjump.
noSuperjumpAfterRelease :: Assertion
noSuperjumpAfterRelease = do
  let level = safeScene [floorAt Ground 0] [V3 0 6 (-25)] [0]
      states = run level [lookAt 0 0 12 (Press GA), lookAt 600 0 12 (Release GA), lookAt 620 0 89 (Press Crouch)] 1.5
  assertBool "no crouch in the air" (not (any (\p -> p.crouched && not p.grounded) (drop 40 states)))
  assertBool "no upward launch" (maximum [p.vel.y | p <- drop 40 states] < 12)

-- | At the same charge, a superjump climbs higher than a slingshot looking straight up.
superjumpBeatsSling :: Assertion
superjumpBeatsSling = do
  let level = safeScene [floorAt Ground 0] [V3 0 6 (-25)] [0]
      peak t k = maximum [p.pos.y | p <- run level [lookAt 0 0 12 (Press GA), lookAt t 0 89 k] 4]
      pairs = [(t, peak t (Press Crouch), peak t (Press Jump)) | t <- [200, 600, 1000]]
  printf "    launch time -> superjump / upward sling peak: %s\n" (show [(t, round1 a, round1 b) | (t, a, b) <- pairs])
  assertBool "higher when charged" (and [a > b | (t, a, b) <- pairs, t >= 600])
  assertBool "grows with charge" (and (zipWith (\(_, a, _) (_, b, _) -> b > a) pairs (drop 1 pairs)))
  where
    round1 x = fromIntegral (round (x * 10) :: Int) / 10 :: Double

-- | A one-GA section allows one GA; a refresh orb gives it back.
gaLimit :: Assertion
gaLimit = do
  let mk orbs =
        (safeScene [floorAt Ground 0] [V3 0 4 (-12), V3 0 4 (-40)] [])
          { checkpoints = [Checkpoint{cpCentre = c, cpRadius = r, cpGa = Uses 1, cpHint = ""} | (c, r) <- [(0, 1000), (V3 0 0 (-5000), 3.5)]]
          , orbs
          }
      script =
        [ lookAt 100 0 8 (Press GA)
        , lookAt 600 0 0 (Release GA)
        , lookAt 2300 0 3 Look
        , lookAt 2310 0 3 (Press GA)
        ]
      gas level = length [() | (a, b) <- let s = run level script 3 in zip s (drop 1 s), isNothing a.ga, isJust b.ga]
      refresh = Orb{orbCentre = V3 0 4 (-9), orbRadius = 1.5, orbKind = Refresh}
  assertEqual "one GA without a refresh" 1 (gas (mk []))
  assertEqual "a second GA after a refresh" 2 (gas (mk [refresh]))

-- | Reaching a checkpoint resets the GA cooldown, also for a GA that is still
-- active when it lands there.
checkpointResetsCooldown :: Assertion
checkpointResetsCooldown = do
  let level = scene [floorAt Ground 0] [V3 0 1.5 (-12)] [0, V3 0 0 (-9), V3 0 0 (-60)]
      states releases = run level (lookAt 100 0 3 (Press GA) : releases) 2
      reached s = [(a, b) | (a, b) <- zip s (drop 1 s), b.checkpoint > a.checkpoint]
      held = states []
      released = states [lookAt 400 0 3 (Release GA)]
  assertEqual "reached during the GA" [True] [isJust b.ga | (_, b) <- reached held]
  assertBool "the GA ended" (any (isNothing . (.ga)) (dropWhile (isNothing . (.ga)) held))
  assertEqual "no cooldown after it" 0 (maximum [b.cooldown | b <- held, isNothing b.ga])
  assertEqual "reached on cooldown" [(True, 0)] [(a.cooldown > 0, b.cooldown) | (a, b) <- reached released]

-- | Walking out of the checkpoint circle onto the ground is a death.
groundRespawns :: Assertion
groundRespawns = do
  let level = scene [floorAt Ground 0] [] [0]
      states = run level [at 0 (Press Forward)] 3
  assertBool "safe inside the circle" (all (\p -> p.deaths == 0) (take (round (0.5 * simRate)) states))
  assertBool "died" ((last states).deaths >= 1)
  assertBool "never stood outside the circle" (all (\p -> not p.grounded || hdist p.pos 0 <= 3.5) states)

-- | Landing in the next checkpoint without its orb resets you; with it, it counts.
requiredOrbResets :: Assertion
requiredOrbResets = do
  let level orbAt =
        (scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-60)])
          { orbs = [Orb{orbCentre = orbAt, orbRadius = 1, orbKind = RequiredFor 1}]
          }
      walk orbAt = run (level orbAt) [at 0 (Press Forward)] 1.2
      without = walk (V3 20 1 0)
      with = walk (V3 0 1 (-3))
  assertBool "reset without the orb" (any (\p -> p.deaths >= 1) without)
  assertBool "never reached it" (all (\p -> p.checkpoint == 0) without)
  assertEqual "notice shows 0/1" (Just (0, 1)) (listToMaybe [(n.orbsHave, n.orbsNeed) | Just n <- map (.orbNotice) without])
  assertBool "reached with the orb" (any (\p -> p.checkpoint == 1) with)
  assertBool "no notice with the orb" (all (isNothing . (.orbNotice)) with)

-- | After the finish the ground is safe, deaths stop counting and GA is unlimited.
freeMode :: Assertion
freeMode = do
  let level =
        (scene [floorAt Ground 0] [] [0, V3 0 0 (-6)])
          { checkpoints = [Checkpoint{cpCentre = c, cpRadius = 3.5, cpGa = Uses 1, cpHint = ""} | c <- [0, V3 0 0 (-6)]]
          }
      states = run level [at 0 (Press Forward), at 3500 Respawn] 4
      final = last states
  assertBool "finished" (isJust final.finishedAt)
  assertBool "walked far past the finish" (any (\p -> p.grounded && hdist p.pos (V3 0 0 (-6)) > 6) states)
  assertEqual "no deaths" 0 final.deaths
  assertEqual "unlimited GA, also after R" Unlimited final.gaLeft

-- | In free mode every crystal can be targeted and beamed, whatever its turn,
-- and a beam stays on the crystal it is on.
freeModeCrystals :: Assertion
freeModeCrystals = do
  let first = V3 0 4 (-16)
      second = V3 10 4 (-6)
      level = scene [floorAt Ground 0] [first, second] [0, V3 0 0 (-6)]
      states = run level [at 0 (Press Forward), at 1000 (Release Forward), lookAt 1100 (-90) 12 (Press Beam), lookAt 1200 0 12 Look, lookAt 1300 0 12 (Press GA)] 1.5
      final = last states
  assertEqual "one before the finish" [first] (activeCrystals level (head states))
  assertEqual "all after it" [first, second] (activeCrystals level final)
  assertEqual "beam on the second" (Just second) (fst <$> final.beam)
  assertEqual "GA to the first" (Just first) ((.gaGoal) <$> final.ga)

bhopScene :: [(Material, Poly)] -> Level
bhopScene extra = scene (floorAt Ground 0 : extra) [V3 0 3 (-16)] [0, V3 0 0 (-80)]

-- | GA from the start circle, cancel, and press jump well after (not a launch).
cancelScript :: [Event]
cancelScript = [lookAt 300 0 8 (Press GA), lookAt 800 0 8 (Release GA), lookAt 1000 0 8 (Press Jump)]

landingJumps :: [PlayerState] -> [Int]
landingJumps states =
  [i | (i, (a, b)) <- zip [0 :: Int ..] (zip states (drop 1 states)), a.pos.z < -4, a.vel.y < 0, b.vel.y > 0, isNothing b.ga]

-- | GA Cancel Bhop: GA, cancel it, hold jump to glide, land: one bhop, no death.
gaCancelBhop :: Assertion
gaCancelBhop = do
  let states = run (bhopScene []) cancelScript 3.5
      hops = landingJumps states
  assertBool "bhopped on landing" (not (null hops))
  assertEqual "the feedback comes on that tick only" (take 1 hops) [i | (i, (a, b)) <- zip [0 ..] (zip states (drop 1 states)), bhopped a b]
  assertEqual "no death on that landing" 0 (states !! (head hops + 1)).deaths

-- | Only one: the next landing, jump still held, is a death.
oneBhopOnly :: Assertion
oneBhopOnly = do
  let states = run (bhopScene []) cancelScript 6
  assertEqual "one bhop" 1 (length (landingJumps states))
  assertBool "the landing after it is a death" ((last states).deaths >= 1)

-- | Jumping off the ground before the GA uses the bhop up.
jumpBeforeGaNoBhop :: Assertion
jumpBeforeGaNoBhop = do
  let states = run (bhopScene []) [lookAt 300 0 8 (Press Jump), lookAt 400 0 8 (Press GA), lookAt 800 0 8 (Release GA)] 3.5
  assertEqual "no bhop" 0 (length (landingJumps states))
  assertBool "no bhop feedback for a jump off the ground" (not (or (zipWith bhopped states (drop 1 states))))
  assertBool "died on landing" ((last states).deaths >= 1)

-- | Bhop Reset: touching a safe surface (a slippery slab) after the bhop stores a new one.
bhopReset :: Assertion
bhopReset = do
  let slab = (Slippery, box (V3 0 0.25 (-21.25)) (V3 3 0.25 1.75))
      events = cancelScript <> [lookAt 1000 0 8 (Press Forward)]
      without = run (bhopScene []) events 6
      with = run (bhopScene [slab]) events 6
      firstDeath ss = length (takeWhile (\p -> p.deaths == 0) ss)
  printf "    bhops without the slab %d (died at tick %d), with it %d (died at tick %d)\n" (length (landingJumps without)) (firstDeath without) (length (landingJumps with)) (firstDeath with)
  assertEqual "the slab stores one more bhop" (length (landingJumps without) + 1) (length (landingJumps with))

-- | Turning in the air at air speed keeps the speed (no Quake air-strafe gain).
airTurnKeepsSpeed :: Assertion
airTurnKeepsSpeed = do
  let start = (newPlayer level){pos = V3 0 50 0, vel = V3 0 0 (-runSpeed)}
      level = scene [] [] [0]
      events = at 0 (Press Forward) : [lookAt t (t / 500 * 90) 0 Look | t <- [10, 20 .. 500]]
      states = runFrom level start events 0.8
      speeds = [norm (horizontal p.vel) | p <- states]
      final = horizontal (last states).vel
  printf "    horizontal speed: max %.2f, final velocity (%.2f, %.2f)\n" (maximum speeds) final.x final.z
  assertBool "never faster than running" (maximum speeds <= runSpeed + 1e-9)
  assertBool "now moving left" (final.x < -(0.9 * runSpeed))

-- | Above the air speed, strafing turns the velocity without changing its size.
fastAirTurn :: Assertion
fastAirTurn = do
  let level = scene [] [] [0]
      start = (newPlayer level){pos = V3 0 50 0, vel = V3 0 0 (-14.3), boost = boostTime}
      final = horizontal (last (runFrom level start [at 0 (Press GA), at 0 (Press StrafeLeft)] 0.5)).vel
      turnedDeg = atan2 (-final.x) (-final.z) * 180 / pi
  printf "    turned %.1f deg in 0.5 s at %.2f m/s\n" turnedDeg (norm final)
  assertBool "speed kept" (abs (norm final - 14.3) < 1e-6)
  assertBool "about 70 deg/s" (turnedDeg > 25 && turnedDeg < 50)

-- | Respawn (R) goes back to the last checkpoint reached, not the start.
respawnKey :: Assertion
respawnKey = do
  let level = scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-40)]
      states = run level [at 0 (Press Forward), at 1000 Respawn] 1.01
      final = last states
  assertEqual "reached the second checkpoint" 1 final.checkpoint
  assertEqual "not a death" 0 final.deaths
  assertBool "back at it" (hdist final.pos (V3 0 0 (-6)) < 0.2)

-- | Failing before the first checkpoint restarts the timer; later it keeps running.
timerResetsOnFirstSection :: Assertion
timerResetsOnFirstSection = do
  let level = scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-40)]
      early = last (run level [at 500 Respawn] 0.6)
  assertBool "restarted at the start" (early.ticks <= round (0.2 * simRate))
  let late = last (run level [at 0 (Press Forward), at 1000 Respawn] 1.01)
  assertEqual "reached the second checkpoint" 1 late.checkpoint
  assertBool "kept running after it" (late.ticks >= round simRate)

-- | GA held with nothing targeted starts the moment the crosshair finds a crystal.
gaBuffer :: Assertion
gaBuffer = do
  let level = safeScene [floorAt Ground 0] [V3 0 5 (-15)] [0]
      states = run level [lookAt 0 90 0 (Press GA), lookAt 300 0 15 Look] 1
      started = length (takeWhile (isNothing . (.ga)) states)
  printf "    GA started on tick %d (look at the crystal on tick %d)\n" started (floor (0.3 * simRate) :: Int)
  assertBool "starts on the look" (started == (floor (0.3 * simRate) :: Int))
  let released = run level [lookAt 0 90 0 (Press GA), lookAt 100 90 0 (Release GA), lookAt 300 0 15 Look] 1
  assertBool "not after letting go" (all (isNothing . (.ga)) released)

-- | GA held through a launch starts the next one, once the boost and the cooldown are
-- over. After a respawn it has to be pressed again.
gaHeldThroughLaunch :: Assertion
gaHeldThroughLaunch = do
  let level = safeScene [floorAt Ground 0] [V3 0 1 (-25)] [0]
      launched = [lookAt 0 0 0 (Press GA), lookAt 500 180 60 (Press Jump), lookAt 700 0 (-10) Look]
      starts events = [i | (i, (a, b)) <- zip [1 :: Int ..] (let s = run level events 5 in zip s (drop 1 s)), isNothing a.ga, isJust b.ga]
      again = fromIntegral (head (starts launched)) * tickDt - 0.5
  printf "    the next GA starts %.2f s after the launch\n" again
  assertBool "after the boost and the cooldown" (abs (again - boostTime - gaCooldown) < 0.05)
  assertEqual "not after a respawn" [] (starts (launched ++ [at 1000 Respawn]))

-- | Logged: GA stops 3.7 m before a crystal on the player's level, and right at one 10 m
-- up, 0.5 m above its middle. Then the player falls.
gaStopsShort :: Assertion
gaStopsShort = forM_ [(0, 3.7), (10, 0)] $ \(up', short) -> do
  let crystal = V3 0 (standHeight / 2 + up') (-20)
      level = safeScene [floorAt Ground 0] [crystal] [0]
      states = run level [Event 0 0 (atan2 up' 20) (Press GA)] 3
      stop = centre (last [p | p <- states, Just g <- [p.ga], not g.gaCoast]) - crystal
  printf "    %2.0f m up: stops %.2f m before the crystal and %.2f m above it\n" up' stop.z stop.y
  assertBool "where Overwatch does" (norm (stop - V3 0 0.5 short) < 0.2)
  assertBool "then falls" ((last states).pos.y < 0.01)

-- | Logged: seconds from the start of GA to the launch, the pitch, and the speed.
launchSpeeds :: Assertion
launchSpeeds = forM_ [(0.72, -10.1, 15.371), (1.024, 55.5, 19.059), (1.5, -68.1, 19.603), (1.3, -88.9, 20.4), (1.4, 30.2, 18.155)] $ \(time, pitch', logged) -> do
  let speed = norm (launchVelocity (chargeOf time) (dirOf 0 (pitch' * pi / 180)))
  assertBool (printf "%.1f degrees: %.3f, logged %.3f" pitch' speed logged) (abs (speed - logged) < 0.03)

-- | Logged: pressing jump in a fast fall throws the player up a little.
glideCatchesFall :: Assertion
glideCatchesFall = forM_ [(11.66, -20.47, 2.81), (17.12, -19.13, 6.2), (17.83, -16.66, 2.49)] $ \(over, fall, logged) -> do
  let level = safeScene [floorAt Ground 0] [] [0]
      start = (newPlayer level){pos = V3 0 50 0, vel = V3 0 fall (-over)}
      caught = (tickPlayer level [Event 0 0 0 (Press Jump)] start).vel.y
  assertBool (printf "from %.2f: %.2f, logged %.2f" fall caught logged) (abs (caught - logged) < 0.05)

-- | The crystal is where the checkpoint and the refresh orbs say, stays put
-- where nothing is given, and goes back when a respawn puts the orbs back.
oneCrystalMoves :: Assertion
oneCrystalMoves = do
  let place x k n = Crystal (V3 x 4 0) (Turn k n)
      level =
        (scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-12), V3 0 0 (-60)])
          { crystals = [place 1 0 0, place 2 1 0, place 3 1 1]
          , orbs = [Orb{orbCentre = V3 0 1 (-8), orbRadius = 0.5, orbKind = Refresh}]
          }
      states = run level [at 0 (Press Forward), at 1450 Respawn] 3
      places = map head (group [round c.x :: Int | [c] <- map (activeCrystals level) states])
  -- Start, checkpoint 2, its orb, R, the orb again; checkpoint 3 has no place of its own.
  assertEqual "places in order" [1, 2, 3, 2, 3] places
  assertEqual "went on to checkpoint 3" 2 (last states).checkpoint

-- | One player's progress moves only their own crystal.
eachPlayerHasACrystal :: Assertion
eachPlayerHasACrystal = do
  let level = (scene [floorAt Ground 0] [] [0, V3 0 0 (-6), V3 0 0 (-60)]){crystals = [Crystal first (Turn 0 0), Crystal second (Turn 1 0)]}
      first = V3 0 4 (-8)
      second = V3 0 4 (-20)
      -- The first player walks to the next checkpoint; the second beams and waits.
      inputs = [[at 0 (Press Forward)], [lookAt 0 0 15 (Press Beam)]]
      game = iterate (step level []) (step level inputs (newGame level 2)) !! round simRate
  assertEqual "crystals" [[second], [first]] (map (activeCrystals level) game.players)
  assertEqual "the waiting player's beam" [False, True] (map (isJust . (.beam)) game.players)

-- | A GA flies to the place it targeted, exactly as if the crystal hadn't
-- moved, when it goes through an orb that moves the crystal.
gaKeepsItsGoal :: Assertion
gaKeepsItsGoal = do
  let level places =
        (safeScene [floorAt Ground 0] places [0])
          { orbs = [Orb{orbCentre = V3 0 2 (-6), orbRadius = 1, orbKind = Refresh}]
          }
      goal = V3 0 4 (-20)
      other = V3 15 4 0
      fly places = run (level places) [lookAt 0 0 8 (Press GA)] 1
      moving = fly [goal, other]
      flying = [p | p <- moving, isJust p.ga]
  assertBool "the crystal moved in flight" (any (\p -> activeCrystals (level [goal, other]) p == [other]) flying)
  assertEqual "same path as without the move" (map (.pos) (fly [goal])) (map (.pos) moving)

-- | The beam stays attached when an orb moves the crystal, and GA goes to its
-- new place while facing away from it.
beamFollowsCrystal :: Assertion
beamFollowsCrystal = do
  let far = V3 12 4 0
      level =
        (safeScene [floorAt Ground 0] [V3 0 4 (-12), far] [0])
          { orbs = [Orb{orbCentre = V3 0 1 (-3), orbRadius = 0.5, orbKind = Refresh}]
          }
      states = run level [lookAt 0 0 10 (Press Beam), lookAt 10 0 10 (Press Forward), lookAt 1200 0 10 (Press GA)] 1.7
      moved = dropWhile (\p -> activeCrystals level p /= [far]) states
  assertBool "beam attached" (isJust (head states).beam)
  assertBool "the crystal moved" (not (null moved))
  assertBool "the beam never broke" (all (isJust . (.beam)) states)
  assertBool "GA flew toward the new place" (isJust (last states).ga && (last states).vel.x > 5)

-- | A beam already out of range for 1 s breaks 0.5 s later, though an orb moves
-- the crystal (to another place out of range) in between.
beamTimerRunsOn :: Assertion
beamTimerRunsOn = do
  let start = V3 0 4 (-40)
      far = V3 40 4 0
      level =
        (safeScene [floorAt Ground 0] [start, far] [0])
          { orbs = [Orb{orbCentre = V3 0 1 (-1.5), orbRadius = 0.5, orbKind = Refresh}]
          }
      states = runFrom level (newPlayer level){beam = Just (start, 1)} [at 0 (Press Forward)] 1
      beamed = takeWhile (isJust . (.beam)) states
      seconds = fromIntegral (length beamed) / simRate :: Double
  assertBool "the crystal moved while beamed" (activeCrystals level (head beamed) /= [far] && activeCrystals level (last beamed) == [far])
  assertBool ("broke after " <> show seconds <> " s") (abs (seconds - 0.5) < 0.02)

-- | Crystals don't block movement or sight: a fast run goes straight through one.
crystalsNoCollision :: Assertion
crystalsNoCollision = do
  let level = scene [] [V3 0 1 (-6)] [0]
      start = (newPlayer level){pos = 0, vel = V3 0 5 (-15)}
      fly crystals = map (.pos) (runFrom level{crystals} start [] 0.8)
  assertBool "the level has no crystal solids" (null level.solids)
  assertBool "flew past the crystal" (any ((< -8) . (.z)) (fly level.crystals))
  assertEqual "as if it wasn't there" (fly []) (fly level.crystals)

-- | Strafing during GA does nothing.
noSteeringInGa :: Assertion
noSteeringInGa = do
  let level = safeScene [floorAt Ground 0] [V3 0 6 (-25)] [0]
      path events = [p.pos | p <- run level events 1.2, isJust p.ga]
      plain = path [lookAt 0 0 12 (Press GA)]
      strafed = path [lookAt 0 0 12 (Press GA), lookAt 200 0 12 (Press StrafeRight)]
  assertEqual "same path" plain strafed

-- | After a slingshot, the movement keys steer again.
airControlAfterLaunch :: Assertion
airControlAfterLaunch = do
  let level = safeScene [floorAt Ground 0] [V3 0 6 (-25)] [0]
      base = [lookAt 0 0 12 (Press GA), lookAt 600 0 20 (Press Jump), lookAt 700 0 20 (Release GA)]
      sideways events = (last (run level events 1.6)).pos.x
      plain = sideways base
      strafed = sideways (base ++ [lookAt 710 0 20 (Press StrafeRight)])
  printf "    sideways drift in 0.9 s of air: %.2f m\n" (strafed - plain)
  assertBool "steers" (strafed - plain > 2)

replayDeterministic :: Level -> Assertion
replayDeterministic course = do
  let level = course
      events = slingScript
  assertEqual "same log, same run" (run level events 3) (run level events 3)
  let s = run level events 3
      fastest = minimumBy (comparing (.pos.z)) s
      highest = maximumBy (comparing (.pos.y)) s
  printf "    on the course: furthest z %.1f, highest y %.1f\n" fastest.pos.z highest.pos.y

-- * View rotations ("Mparkour.Math", used by the renderer)

near :: Vec -> Vec -> Bool
near a b = norm (a - b) < 1e-9

-- | The camera's forward axis (-z) is the sim's look direction, for any yaw and pitch.
cameraMatchesSim :: Level -> Assertion
cameraMatchesSim course =
  sequence_
    [ assertBool (printf "yaw %.1f pitch %.1f" yaw pitch) (near (rotate (look yaw pitch) (V3 0 0 (-1))) (lookDir p))
    | yaw <- [-3, -1.2, 0, 0.4, 2.5]
    , pitch <- [-1.5, -0.3, 0, 0.8, 1.5]
    , let p = (newPlayer course){yaw, pitch}
    ]

fromUnitVectorsTurns :: Assertion
fromUnitVectorsTurns =
  sequence_
    [ assertBool (show (a, b)) (near (rotate (fromUnitVectors a b) a) b && near (rotate (conjugate (fromUnitVectors a b)) b) a)
    | a <- dirs
    , b <- dirs
    ]
  where
    dirs = map normalize [V3 0 1 0, V3 0 (-1) 0, V3 1 0 0, V3 0.3 (-0.2) (-0.9), V3 (-0.3) 0.2 0.9]

-- | A recorded run from a checkpoint reaches the next one without dying.
sectionClears :: Level -> Int -> [Event] -> Assertion
sectionClears course i events = do
  let start = (newPlayer course){checkpoint = i, pos = (course.checkpoints !! i).cpCentre}
      states = runFrom course start events 8
  assertBool "reached the next checkpoint" (any (\p -> p.checkpoint == i + 1 && p.deaths == 0) states)

-- * Map files ("Mparkour.MapFile")

defaultBrush :: String -> String
defaultBrush tex = boxBrush tex (-64, -64, -16) (64, 64, 16)

-- | A box between two corners, in map units, as TrenchBroom writes it.
boxBrush :: String -> (Int, Int, Int) -> (Int, Int, Int) -> String
boxBrush tex (x0, y0, z0) (x1, y1, z1) =
  unlines
    ( ["{"]
        ++ [ unwords ["(" <> p a <> ")", "(" <> p b <> ")", "(" <> p c <> ")", tex, "0 0 0 1 1"]
           | (a, b, c) <-
               [ ((x0, y0, z0), (x0, y0 + 1, z0), (x0, y0, z0 + 1))
               , ((x0, y0, z0), (x0, y0, z0 + 1), (x0 + 1, y0, z0))
               , ((x0, y0, z0), (x0 + 1, y0, z0), (x0, y0 + 1, z0))
               , ((x1, y1, z1), (x1, y1 + 1, z1), (x1 + 1, y1, z1))
               , ((x1, y1, z1), (x1 + 1, y1, z1), (x1, y1, z1 + 1))
               , ((x1, y1, z1), (x1, y1, z1 + 1), (x1, y1 + 1, z1))
               ]
           ]
        ++ ["}"]
    )
  where
    p (x, y, z) = " " <> unwords (map show [x, y, z]) <> " "

testMap :: [String] -> [String] -> String
testMap brushes more =
  unlines (["// Game: mparkour", "{", "\"classname\" \"worldspawn\"", "\"name\" \"Test\""] ++ brushes ++ ["}", start] ++ more)
  where
    start = entityWith [("classname", "checkpoint"), ("number", "1")] [boxBrush "mparkour/checkpoint" (-32, -32, 0) (32, 32, 8)]

entity :: [(String, String)] -> String
entity kvs = entityWith kvs []

entityWith :: [(String, String)] -> [String] -> String
entityWith kvs brushes = unlines (["{"] ++ ["\"" <> k <> "\" \"" <> v <> "\"" | (k, v) <- kvs] ++ brushes ++ ["}"])

parsed :: String -> IO Level
parsed = either assertFailure pure . parseMap

mapBrushBox :: Assertion
mapBrushBox = do
  level <- parsed (testMap [defaultBrush "mparkour/ground"] [])
  case level.solids of
    [s] -> do
      assertBool ("min " <> show s.poly.polyMin) (near s.poly.polyMin (V3 (-2) (-0.5) (-2)))
      assertBool ("max " <> show s.poly.polyMax) (near s.poly.polyMax (V3 2 0.5 2))
      assertEqual "faces" 6 (length (polyFaces s.poly))
      assertEqual "material" Ground s.material
      assertBool "inside" (fst (signedDistance s.poly (V3 0 0 0)) < 0)
      assertBool "above" (abs (fst (signedDistance s.poly (V3 0 1.5 0)) - 1) < 1e-9)
    ss -> assertFailure (show (length ss) <> " solids")

mapEntities :: Assertion
mapEntities = do
  level <-
    parsed
      ( testMap
          [defaultBrush "mparkour/slippery"]
          [ entityWith [("classname", "checkpoint"), ("number", "2"), ("ga", "unlimited"), ("hint", "Go")] [boxBrush "mparkour/checkpoint" (-128, -448, 0) (128, -192, 8)]
          , entity [("classname", "crystal"), ("origin", "32 -160 128"), ("checkpoint", "2"), ("orbs", "1")]
          , entityWith [("classname", "orb_required"), ("checkpoint", "2")] [boxBrush "mparkour/orb" (-48, -208, 208) (48, -112, 304)]
          , entityWith [("classname", "orb_refresh")] [boxBrush "mparkour/orb" (-16, -176, 240) (16, -144, 272)]
          , entityWith [("classname", "trigger_kill")] [defaultBrush "mparkour/kill"]
          ]
      )
  assertEqual "material" [Slippery] (map (.material) level.solids)
  -- A checkpoint's circle is on its brush's bottom, as wide as the brush.
  assertEqual "checkpoints" [(V3 0 0 0, 1, Uses 1, ""), (V3 0 0 10, 4, Unlimited, "Go")] [(c.cpCentre, c.cpRadius, c.cpGa, c.cpHint) | c <- level.checkpoints]
  assertEqual "crystals" [(V3 1 4 5, Turn 1 1)] [(c.crystalPos, c.crystalTurn) | c <- level.crystals]
  -- An orb is the sphere in the middle of its brush.
  assertEqual "orbs" [(RequiredFor 1, V3 0 8 5, 1.5), (Refresh, V3 0 8 5, 0.5)] [(o.orbKind, o.orbCentre, o.orbRadius) | o <- level.orbs]
  assertEqual "kill zones" 1 (length level.killZones)
  assertEqual "name" "Test" level.levelName

mapValve :: Assertion
mapValve = do
  let valve = map (\l -> if take 1 l == "(" then unwords (take 16 (words l)) <> " [ 1 0 0 0 ] [ 0 -1 0 0 ] 0 1 1" else l) (lines (defaultBrush "mparkour/ground"))
  level <- parsed (testMap [unlines valve] [])
  assertEqual "one solid" 1 (length level.solids)

mapErrors :: Assertion
mapErrors = do
  let fails what src want = case parseMap src of
        Left err -> assertBool (what <> ": " <> err) (want `isInfixOf` err)
        Right _ -> assertFailure (what <> " was accepted")
  fails "a gap in the numbers" (testMap [] [entityWith [("classname", "checkpoint"), ("number", "3")] [defaultBrush "x"]]) "line 20: checkpoints must be numbered"
  fails "a checkpoint without a brush" (testMap [] [entity [("classname", "checkpoint"), ("number", "2")]]) "needs a brush"
  fails "an unknown entity" (testMap [] [entity [("classname", "monster_ogre"), ("origin", "0 0 0")]]) "monster_ogre"
  fails "a crystal without a checkpoint" (testMap [] [entity [("classname", "crystal"), ("origin", "0 0 0")]]) "needs a checkpoint"
  let crystalAt k = entity [("classname", "crystal"), ("origin", "0 0 0"), ("checkpoint", k)]
  fails "a crystal for a missing checkpoint" (testMap [] [crystalAt "2"]) "must be one of 1 to 1"
  fails "two crystals at once" (testMap [] [crystalAt "1", crystalAt "1"]) "only one can be active"
  fails "an open brush" (testMap [unlines (take 4 (lines (defaultBrush "x"))) <> "}"] []) "line 5"
  fails "a missing brace" "{\n\"classname\" \"worldspawn\"\n" "doesn't end"

-- | Touching ground during a GA flight doesn't reset; it would once GA ends.
gaTouchingGroundIsSafe :: Assertion
gaTouchingGroundIsSafe = do
  let level = scene [floorAt Ground 0] [V3 0 0.2 (-20)] [0, V3 0 0 (-60)]
      states = run level [lookAt 0 0 0 (Press GA)] 0.6
      flying = [p | p <- states, isJust p.ga]
  assertBool "was flying" (not (null flying))
  assertBool "touched the ground while flying" (any (.grounded) flying)
  assertEqual "no death during the flight" 0 (maximum [p.deaths | p <- take (length flying + 1) states])

-- | The ray out of the tip of web/models/wand.glb, which leans away from the hand,
-- goes through the target wherever it is.
crookedAim :: Assertion
crookedAim = sequence_ [passes from target | from <- [mempty, axisAngle (V3 1 0 0) (-1.2)], target <- [V3 0 0 (-10), V3 (-3) 1 (-2), V3 4 (-6) 5, V3 0.5 (-0.6) (-0.3)]]
  where
    point = V3 0 0.613 (-0.089)
    along = normalize (V3 0 0.94 (-0.34))
    passes from target = do
      let turn = aiming point along from target
          toTarget = target - rotate turn point
      assertBool ("misses " <> show target) (norm (normalize toTarget - rotate turn along) < 1e-6)
