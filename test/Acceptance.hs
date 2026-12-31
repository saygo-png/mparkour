-- | The acceptance tests of AGENTS.md section 8: tiny scenes, input scripts and an expected outcome.
module Main (main) where

import CourseRuns (sectionRuns)
import Data.Ix (range)
import Data.List (isSuffixOf)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Mparkour.Bindings
import Mparkour.Feedback
import Mparkour.Ghosts
import Mparkour.Level
import Mparkour.MapFile (parseAbout, parseMap)
import Mparkour.Prelude
import Mparkour.Procedural hiding (Stage (..), steps)
import Mparkour.Procedural qualified as Procedural
import Mparkour.Scheme (Scheme, builtIn, roles)
import Mparkour.Sim hiding (pulling)
import Mparkour.Sim qualified as Sim
import Mparkour.Track (Obstacle (..), crystalOf, cuboid, outOfSight)
import Mparkour.Ways hiding (Start (..), plain)
import Mparkour.Ways qualified
import PlayTests (playTests)
import System.Directory (listDirectory)
import System.Random (mkStdGen, randomRs)
import Test.Tasty
import Test.Tasty.HUnit

-- | Course tests use web/maps/test-course.map, which must not change (its recorded
-- runs in test/CourseRuns.hs would break). The other maps are only checked to load.
main :: IO ()
main = do
  course <- loadMap "web/maps/test-course.map"
  saves <- map (T.breakOn " ") . lines . decodeUtf8 <$> readFileBS "test/saves.txt"
  gameMaps <- map ("web/maps/" <>) . filter (".map" `isSuffixOf`) <$> listDirectory "web/maps"
  defaultMain $
    testGroup
      "acceptance"
      [ -- The slowest first, so that no core waits for them at the end. These share their sections: at the same
        -- time, they would all wait for them.
        dependentTestGroup "feedback" AllFinish feedbackTests
      , testGroup "procedural maps" proceduralTests
      , testGroup "game maps load" [testCase path (void (loadMap path)) | path <- gameMaps]
      , testGroup "map files" mapTests
      , testGroup "bindings" bindingTests
      , testGroup "saves load" (saveTests saves)
      , testGroup "colorschemes" [testCase (toString name) (length s @?= length roles) | (name, s) <- builtIn]
      , testGroup "geometry" (geometryTests course)
      , testGroup "ground and air" groundTests
      , testGroup "GA" gaTests
      , testGroup "crouching" crouchTests
      , testGroup "launches" launchTests
      , testGroup "bhops" bhopTests
      , testGroup "checkpoints and orbs" checkpointTests
      , testGroup "crystals and beams" crystalTests
      , testGroup "course sections clear" [testCase ("layer " <> show i) (sectionClears course i events) | (i, events) <- sectionRuns]
      , testCase "a ghost does what its player did, also when it comes late" (ghostFollows course)
      , testCase "the ghost of a run keeps to the timer of the run here" (ghostRaces course)
      , testGroup "the game around the sim" (playTests course)
      , testGroup "ways" wayTests
      ]

loadMap :: FilePath -> IO Level
loadMap path = either (assertFailure . ((path <> ": ") <>) . toString) pure . parseMap . decodeUtf8 =<< readFileBS path

-- | A recorded run from a checkpoint reaches the next one without dying.
sectionClears :: Level -> Int -> [Event] -> Assertion
sectionClears course i events = assertBool "reached the next checkpoint" (any clears (course.checkpoints !? i))
  where
    clears from = any (\p -> p.checkpoint == i + 1 && p.deaths == 0) (runFrom course (newPlayer course){checkpoint = i, pos = from.cpCentre} events 8)

-- * Scenes and scripts

-- | A scene: solids, the crystal's places in the first section (it moves to the
-- next at every refresh orb), and the centres of the checkpoint circles.
scene :: [(Material, Poly)] -> [Vec] -> [Vec] -> Level
scene solids places cps =
  emptyLevel
    { solids = map (uncurry Solid) solids
    , crystals = [Crystal c (Turn 0 i) | (i, c) <- zip [0 ..] places]
    , checkpoints = map (circle 3.5 Unlimited) cps
    }

-- | A scene on the ground, all of it in one checkpoint circle, so it is safe everywhere.
safeScene :: [(Material, Poly)] -> [Vec] -> Level
safeScene solids places = (scene (ground : solids) places []){checkpoints = [circle 1000 Unlimited 0]}

circle :: Double -> GaLimit -> Vec -> Checkpoint
circle cpRadius cpGa cpCentre = Checkpoint{cpCentre, cpRadius, cpGa, cpHint = ""}

orb :: OrbKind -> Double -> Vec -> Orb
orb orbKind orbRadius orbCentre = Orb{orbCentre, orbRadius, orbKind, orbSection = 0}

ground :: (Material, Poly)
ground = (Ground, box (V3 0 (-1) (-50)) (V3 100 1 100))

-- | A box: centre and half extents.
box :: Vec -> Vec -> Poly
box middle half = brush middle half []

-- | A ramp in the same box: low at -z, rising to full height at +z.
ramp :: Vec -> Vec -> Poly
ramp middle half = brush middle half [normalize (V3 0 half.z (-half.y))]

-- | A box around a centre, cut through it by planes that face these ways.
brush :: Vec -> Vec -> [Vec] -> Poly
brush middle half cuts = fromMaybe (error "the planes leave nothing") (brushPoly ([Plane n (dot n middle + dot (abs n) half) | n <- sides <> map negate sides] <> [Plane n (dot n middle) | n <- cuts]))
  where
    sides = [V3 1 0 0, up, V3 0 0 1]

at :: Double -> EventKind -> Event
at t = lookAt t 0 0

lookAt :: Double -> Double -> Double -> EventKind -> Event
lookAt t yawDeg pitchDeg = Event t (radians yawDeg) (radians pitchDeg)

radians :: Double -> Double
radians = (* (pi / 180))

run :: Level -> [Event] -> Double -> [PlayerState]
run level = runFrom level (newPlayer level)

runFrom :: Level -> PlayerState -> [Event] -> Double -> [PlayerState]
runFrom level p events seconds = runLog level p events (round (seconds * simRate))

-- | How a run ends.
atEnd :: [PlayerState] -> PlayerState
atEnd = lastOr (newPlayer emptyLevel)

-- | How a run is after some seconds.
atTime :: Double -> [PlayerState] -> PlayerState
atTime seconds = atEnd . take (1 + round (seconds * simRate))

highest, lowest :: [Double] -> Double
highest = foldl' max (-(1 / 0))
lowest = foldl' min (1 / 0)

placed :: Level -> Vec -> PlayerState
placed level pos = (newPlayer level){pos}

-- | A sequence's neighbours.
steps :: [a] -> [(a, a)]
steps xs = zip xs (drop 1 xs)

hdist :: Vec -> Vec -> Double
hdist a b = norm (horizontal (a - b))

near :: Vec -> Vec -> Bool
near a b = norm (a - b) < 1e-9

flying, pulling :: PlayerState -> Bool
flying p = isJust p.ga
pulling p = any ((== 0) . (.gaCoast)) p.ga

-- | An assertion about a value, shown when it fails.
check :: (Show a) => String -> (a -> Bool) -> a -> Assertion
check what ok x = assertBool (what <> ", not " <> show x) (ok x)

-- * Map files

mapTests :: [TestTree]
mapTests =
  [ testCase "difficulty" $ do
      let rated :: Text -> Text
          rated d = either (const "error") (maybe "none" difficultyName . (.difficulty)) (parseMap (testMap ["\"difficulty\" " <> show d] []))
      map rated ["", "low intermediate", "Super Expert", "Eazy"] @?= ["none", "Low Intermediate", "Super Expert", "error"]
  , testCase "brush_planes_make_the_box" $ do
      level <- parsed (testMap [defaultBrush "mparkour/ground"] [])
      case drawn level of
        [s] -> do
          assertBool ("min " <> show s.poly.polyMin) (near s.poly.polyMin (V3 (-2) (-0.5) (-2)))
          assertBool ("max " <> show s.poly.polyMax) (near s.poly.polyMax (V3 2 0.5 2))
          assertEqual "faces" 6 (length (polyFaces s.poly))
          assertEqual "material" Ground s.material
          assertBool "inside" (distanceTo s.poly (V3 0 0 0) < 0)
          assertBool "above" (abs (distanceTo s.poly (V3 0 1.5 0) - 1) < 1e-9)
        ss -> assertFailure (show (length ss) <> " solids")
  , testCase "map_entities" $ do
      level <-
        parsed
          ( testMap
              []
              [ layer "2" "1" [defaultBrush "mparkour/slippery"]
              , entity [("classname", "checkpoint"), ("ga", "unlimited"), ("hint", "Go"), ("_tb_layer", "2")] [boxBrush "mparkour/checkpoint" (-128, -448, 0) (128, -192, 8)]
              , entity [("classname", "crystal"), ("origin", "32 -160 128"), ("orbs", "1"), ("_tb_group", "7")] []
              , entity [("classname", "func_group"), ("_tb_type", "_tb_group"), ("_tb_id", "7"), ("_tb_layer", "2")] []
              , entity [("classname", "orb_required"), ("_tb_layer", "1")] [boxBrush "mparkour/orb" (-48, -208, 208) (48, -112, 304)]
              , entity [("classname", "orb_refresh"), ("_tb_layer", "2")] [boxBrush "mparkour/orb" (-16, -176, 240) (16, -144, 272)]
              , entity [("classname", "trigger_kill")] [defaultBrush "mparkour/kill"]
              ]
          )
      assertEqual "material" [Slippery] (map (.material) (drawn level))
      -- A checkpoint's circle is on its brush's bottom, as wide as the brush.
      assertEqual "checkpoints" [(V3 0 0 0, 1, Uses 1, ""), (V3 0 0 10, 4, Unlimited, "Go")] [(c.cpCentre, c.cpRadius, c.cpGa, c.cpHint) | c <- level.checkpoints]
      assertEqual "crystals" [(V3 1 4 5, Turn 1 1)] [(c.crystalPos, c.crystalTurn) | c <- level.crystals]
      -- An orb is the sphere in the middle of its brush.
      assertEqual "orbs" [(RequiredFor 1, V3 0 8 5, 1.5, 0), (Refresh, V3 0 8 5, 0.5, 1)] [(o.orbKind, o.orbCentre, o.orbRadius, o.orbSection) | o <- level.orbs]
      assertEqual "kill zones" 1 (length level.killZones)
      assertEqual "name" "Test" level.levelName
  , testCase "layers_order_the_checkpoints" $ do
      let named n = entity [("classname", "checkpoint"), ("hint", n), ("_tb_layer", n)] [defaultBrush "x"]
      level <- parsed (testMap [] [layer "3" "2" [], named "3", layer "4" "5" [], layer "2" "1" [], named "2"])
      map (.cpHint) level.checkpoints @?= ["", "2", "3"]
  , testCase "maps_from_windows_keep_their_name" $
      [either id (.levelName) (from (foldMap (<> "\r\n") (lines (testMap [] [])))) | from <- [parseAbout, parseMap]] @?= ["Test", "Test"]
  , testCase "texts_can_have_quotes_and_backslashes" $
      either id (.description) (parseMap (testMap ["\"description\" \"\\o/ \\\"up\\\" C:\\dir\""] [])) @?= "\\o/ \"up\" C:\\dir"
  , testCase "valve_220_faces" $ do
      let valve = map (\l -> if "(" `T.isPrefixOf` l then unwords (take 16 (words l)) <> " [ 1 0 0 0 ] [ 0 -1 0 0 ] 0 1 1" else l) (lines (defaultBrush "mparkour/ground"))
      level <- parsed (testMap [unlines valve] [])
      assertEqual "one solid" 1 (length (drawn level))
  , testCase "map_errors_say_where" $ do
      let fails what src want = case parseMap src of
            Left err -> assertBool (what <> ": " <> toString err) (want `T.isInfixOf` err)
            Right _ -> assertFailure (what <> " was accepted")
      let checkpointIn inLayer = entity ([("classname", "checkpoint")] <> inLayer) [defaultBrush "x"]
          crystalIn inLayer = entity ([("classname", "crystal"), ("origin", "0 0 0")] <> inLayer) []
          inFirst = [("_tb_layer", "1")]
      fails "a checkpoint in the default layer" (testMap [] [checkpointIn []]) "must be in a layer of its own"
      fails "two checkpoints in a layer" (testMap [] [checkpointIn inFirst]) "line 28: the checkpoint on line 14 is in the same layer"
      fails "a checkpoint without a brush" (testMap [] [layer "2" "1" [], entity [("classname", "checkpoint"), ("_tb_layer", "2")] []]) "needs a brush"
      fails "a negative number of GAs" (testMap [] [layer "2" "1" [], entity [("classname", "checkpoint"), ("_tb_layer", "2"), ("ga", "-1")] [defaultBrush "x"]]) "can't read ga \"-1\""
      fails "an unknown entity" (testMap [] [entity [("classname", "monster_ogre"), ("origin", "0 0 0")] []]) "monster_ogre"
      fails "a crystal in the default layer" (testMap [] [crystalIn []]) "must be in a layer with a checkpoint"
      fails "a crystal in a layer without a checkpoint" (testMap [] [layer "2" "1" [], crystalIn [("_tb_layer", "2")]]) "must be in a layer with a checkpoint"
      fails "two crystals at once" (testMap [] [crystalIn inFirst, crystalIn inFirst]) "only one can be active"
      fails "a required orb in the last section" (testMap [] [entity [("classname", "orb_required"), ("_tb_layer", "1")] [defaultBrush "x"]]) "no checkpoint for it to open"
      fails "an open brush" (testMap [unlines (take 4 (lines (defaultBrush "x"))) <> "}"] []) "line 5"
      fails "a missing brace" "{\n\"classname\" \"worldspawn\"\n" "doesn't end"
  ]

-- | A box between two corners, in map units, as TrenchBroom writes it.
boxBrush :: Text -> (Int, Int, Int) -> (Int, Int, Int) -> Text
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

-- | A map with one checkpoint, more in its worldspawn, and more entities.
testMap :: [Text] -> [Text] -> Text
testMap world more =
  unlines (["// Game: mparkour", "{", "\"classname\" \"worldspawn\"", "\"name\" \"Test\""] ++ world ++ ["}", layer "1" "0" [], start] ++ more)
  where
    start = entity [("classname", "checkpoint"), ("_tb_layer", "1")] [boxBrush "mparkour/checkpoint" (-32, -32, 0) (32, 32, 8)]

-- | A layer with an id, a place in the order of layers, and brushes.
layer :: Text -> Text -> [Text] -> Text
layer n place = entity [("classname", "func_group"), ("_tb_type", "_tb_layer"), ("_tb_name", n), ("_tb_id", n), ("_tb_layer_sort_index", place)]

defaultBrush :: Text -> Text
defaultBrush tex = boxBrush tex (-64, -64, -16) (64, 64, 16)

entity :: [(Text, Text)] -> [Text] -> Text
entity kvs brushes = unlines (["{"] ++ ["\"" <> k <> "\" \"" <> v <> "\"" | (k, v) <- kvs] ++ brushes ++ ["}"])

parsed :: Text -> IO Level
parsed = either (assertFailure . toString) pure . parseMap

-- | The solids of a map without the pillars of its checkpoints, which come last.
drawn :: Level -> [Solid]
drawn level = take (length level.solids - length level.checkpoints) level.solids

bindingTests :: [TestTree]
bindingTests =
  [ testCase "any of a command's keys holds it" $
      map (heldCommands (bind (Act Jump) ["KeyV"] defaultBindings)) [["Space"], ["Space", "KeyV"], ["KeyV"], []] @?= [[Act Jump], [Act Jump], [Act Jump], []]
  , testCase "a chord needs all of its keys, in any order" $
      map (heldCommands defaultBindings) [["KeyE", "ShiftLeft", "KeyF"], ["ShiftLeft", "KeyF"]] @?= [[Act GA, RestartRun], [Act GA]]
  , testCase "shared keys are found" $
      map (isShared (bind (Act Crouch) ["Space"] (bind (Act Beam) ["KeyF", "Mouse1", "KeyC"] defaultBindings))) [["Space"], ["KeyC"], ["KeyC", "KeyF", "Mouse1"]] @?= [True, False, True]
  , testCase "saves keep unbound commands and get the new ones" $ do
      let unbound = filter ((/= Act Jump) . fst) defaultBindings
      fromSaved (toSave unbound) @?= unbound
      fromSaved unbound @?= unbound <> [(Act Jump, ["Space"])]
  ]

-- | Saves of players must load, with nothing missing. So test/saves.txt only gets new lines: a change that can't read
-- its old ones would lose what players have.
saveTests :: [(Text, Text)] -> [TestTree]
saveTests saves =
  [ testCase (toString name <> " " <> show n) (toString <$> again text @?= Just (toString text))
  | (n, (name, rest)) <- zip [1 :: Int ..] saves
  , let text = T.drop 1 rest
        again = case name of
          "keys" -> fmap show . readText @Bindings
          "own-schemes" -> fmap show . readText @[(Text, Scheme)]
          "recipe" -> fmap show . readText @Recipe
          "runs" -> fmap show . readText @[Run]
          "start" -> fmap show . readText @Start
          "tick" -> Just . tickToText . tickFromText
          _unknown -> const Nothing
  ]

geometryTests :: Level -> [TestTree]
geometryTests course =
  [ testCase "collider_matches_model" . sequence_ $
      -- Points on the drawn 'polyFaces' are on the collision surface.
      [ do
          check "on the surface" ((< 1e-9) . abs) (distance 0)
          check "outside" ((< 1e-9) . abs . subtract 0.01) (distance 0.01)
          check "inside" (< 0) (distance (-0.01))
      | s <- course.solids
      , face@(a : b : c : _) <- polyFaces s.poly
      , let distance out = distanceTo s.poly (sum face ^/ fromIntegral (length face) + out *^ normalize (cross (b - a) (c - a)))
      ]
  , testGroup "no_invisible_walls" [testCaseInfo ("x = " <> show x) (noInvisibleWalls course x) | x <- [-10, -7.5 .. 10]]
  , testCase "rain lands on top" $ do
      [fst <$> topAt x 1 (box (V3 0 1 0) (V3 2 1 2)) | x <- [-3, 0, 3]] @?= [Nothing, Just 2, Nothing]
      check "on the ramp" (any (\(height, facing) -> abs (height - 1.5) < 1e-6 && facing.y > 0 && facing.z < 0)) (topAt 0 1 (ramp (V3 0 1 0) (V3 2 1 2)))
      -- A turned wall doesn't fill the corners of its bounds.
      [fst <$> (topAt x x =<< cuboid (pi / 4) 0 (V3 3 1 0.2)) | x <- [-1, 0, 1]] @?= [Nothing, Just 1, Nothing]
  , testCase "camera_looks_where_the_sim_looks" . sequence_ $
      [ assertBool (show (yaw, pitch)) (near (rotate (look yaw pitch) (V3 0 0 (-1))) (lookDir (newPlayer course){Sim.yaw, Sim.pitch}))
      | yaw <- [-3, -1.2, 0, 0.4, 2.5]
      , pitch <- [-1.5, -0.3, 0, 0.8, 1.5]
      ]
  , testCase "from_unit_vectors" $ do
      let dirs = map normalize [up, -up, V3 1 0 0, V3 0.3 (-0.2) (-0.9), V3 (-0.3) 0.2 0.9]
      sequence_ [assertBool (show (a, b)) (near (rotate turn a) b && near (rotate (conjugate turn) b) a) | a <- dirs, b <- dirs, let turn = fromUnitVectors a b]
  , testCase "a crooked wand's tip aims at the target" . sequence_ $
      -- The tip of web/models/wand.glb, which leans away from the hand.
      [ assertBool ("misses " <> show target) (norm (normalize (target - rotate turn point) - rotate turn along) < 1e-6)
      | from <- [mempty, axisAngle (V3 1 0 0) (-1.2)]
      , target <- [V3 0 0 (-10), V3 (-3) 1 (-2), V3 4 (-6) 5, V3 0.5 (-0.6) (-0.3)]
      , let point = V3 0 0.613 (-0.089)
            along = normalize (V3 0 0.94 (-0.34))
            turn = aiming point along from target
      ]
  ]

-- | A capsule touches a solid exactly when its segment is within the radius. Checks one x.
noInvisibleWalls :: Level -> Double -> IO String
noInvisibleWalls course x = do
  assertEqual "capsule contacts disagree with the exact distance" [] (take 5 (filter wrong points))
  pure (show (length points) <> " capsule positions checked")
  where
    points = [V3 x y z | y <- [0.5, 2 .. 24], z <- [-250, -246 .. 10]]
    wrong feet = or [if contact then distance > playerRadius + 1e-3 else distance < playerRadius - 1e-3 | s <- course.solids, let (contact, distance) = both s.poly]
      where
        both poly = (isJust (capsuleContact (Capsule a b playerRadius) poly), lowest [distanceTo poly (a + t *^ (b - a)) | t <- [0, 0.02 .. 1]])
        a = feet + V3 0 playerRadius 0
        b = feet + V3 0 (standHeight - playerRadius) 0

groundTests :: [TestTree]
groundTests =
  [ testCase "ground_respawns" $ do
      let states = run (scene [ground] [] [0]) [at 0 (Press Forward)] 3
      assertBool "safe inside the circle" (all (\p -> p.deaths == 0) (take (round (0.5 * simRate)) states))
      assertBool "died" ((atEnd states).deaths >= 1)
      assertBool "never stood outside the circle" (all (\p -> not p.grounded || hdist p.pos 0 <= 3.5) states)
  , -- A stored bhop makes a landing safe, not walking on.
    testCase "holding_jump_does_not_make_walking_safe" $
      check "died" (>= 1) (atEnd (run (scene [ground] [] [0]) [at 0 (Press Jump), at 500 (Press Forward)] 3)).deaths
  , testCase "old_checkpoints_are_ground" $ do
      let states = run (scene [ground] [] [0, V3 0 0 (-6), V3 0 0 (-40)]) [at 0 (Press Forward), at 1100 (Release Forward), at 1200 (Press Back)] 2.5
          back = dropWhile (\p -> p.checkpoint == 0) (takeWhile (\p -> p.deaths == 0) states)
      assertBool "reached the second checkpoint" (not (null back))
      assertBool "died walking back into the first" ((atEnd states).deaths >= 1)
      assertBool "never died before reaching the old circle" (all (\p -> p.pos.z < -2.4) back)
  , testCase "later_checkpoints_are_ground" $ do
      let level = scene [ground] [] [0, V3 0 0 (-20), V3 0 0 (-40)]
          deaths z = (atEnd (runFrom level (placed level (V3 0 0.5 z)) [] 1)).deaths
      map deaths [0, -20, -40] @?= [0, 0, 1]
  , testCase "obstacles_are_ground" $ do
      let level = scene [ground, (Ground, box (V3 0 1 (-10)) (V3 2 1 2))] [] [0]
      assertEqual "died on the obstacle" 1 (atEnd (runFrom level (placed level (V3 0 2.5 (-10))) [] 1)).deaths
  , -- The feet are 0.3 m past the box's edge: a slanted edge normal mustn't nudge the player.
    testCase "no_slide_on_an_edge" $ staysPut (box (V3 0 1 (-10)) (V3 2 1 2)) (V3 2.3 2.5 (-10)) 1.5
  , testCase "no_slide_on_a_slope" $ staysPut (ramp (V3 0 0.75 (-10)) (V3 3 0.75 2)) (V3 0 2 (-10)) 0.3
  , testCase "slippery_is_safe" $ do
      let level = scene [ground, (Slippery, box (V3 0 1 (-10)) (V3 2 1 2))] [] [0]
          states = runFrom level (placed level (V3 0 2.5 (-10))) [at 1000 (Press Jump), at 1100 (Release Jump), at 1500 (Press Crouch)] 3
          final = atEnd states
      assertEqual "no death" 0 final.deaths
      assertBool "on top, held up" (final.slipping && not final.grounded && abs (final.pos.y - 2) < 1e-3)
      assertBool "still in place" (hdist final.pos (V3 0 0 (-10)) < 1e-9)
      assertBool "no jump" (all (\p -> p.pos.y < 2.01) (drop (round simRate) states))
      assertBool "no crouch" (not final.crouched)
  , testCase "slippery_bumps_you_up" $ do
      let states keys = run (safeScene [(Slippery, box 0 (V3 2 1 2))] []){checkpoints = [circle 1000 Unlimited (V3 0 1 0)]} keys 8
          bumps keys = [i | (i, (a, b)) <- zip [0 :: Int ..] (steps (states keys)), a.vel.y <= 0, b.vel.y > 5]
      check "after 3 seconds, and again" (\case [a, b] -> abs (fromIntegral a - 3 * simRate) < 3 && b - a > a; _ -> False) (bumps [])
      check "as high as a jump" ((< 0.05) . abs . subtract 2) (highest [p.pos.y | p <- states []])
  , testCase "slippery_keeps_sideways_speed" $ do
      let ride m =
            let level = safeScene [(m, box (V3 0 1 (-10)) (V3 0.6 1 3))] []
             in (atEnd (runFrom level (placed level (V3 0 2 (-10))){vel = V3 1 0 0} [] 3)).pos
      check "slid off and fell" (\p -> p.x > 1 && p.y < 0.1) (ride Slippery)
      check "ground stops you" (\p -> p.x < 0.1) (ride Ground)
  , -- Logged on a 45 degree roof: in half a second you slide at 4.3 m/s, and walking uphill only takes 0.7 off.
    testCase "slippery_slope" $ do
      let level = safeScene [(Slippery, ramp (V3 0 10 0) (V3 20 10 10))] []
          slide fall keys = (atEnd (runFrom level (placed level (V3 0 (10 + playerRadius * (sqrt 2 - 1)) 0)){vel = V3 0 fall 0} keys 0.5)).vel
      check "slides down" ((< 0.1) . abs . (+ 4.3)) (slide 0 []).z
      check "also walking uphill" ((< 0.1) . abs . (+ 3.6)) (slide 0 [lookAt 0 180 0 (Press Forward)]).z
      check "no bounce" ((< 0.01) . abs) (let v = slide (-12) [] in v.y - v.z)
  , testCase "wall_bounce_speed" $ do
      -- At 30 degrees into the wall.
      let level = scene [(Ground, box (V3 0 5 (-5)) (V3 50 50 0.5))] [] [V3 0 0 10]
          speed = 20
          start = (placed level (V3 0 0 (-3))){vel = V3 (speed * cos (pi / 6)) 0 (-(speed * sin (pi / 6))), boost = boostTime, boostKept = True}
          states = runFrom level start [at 0 (Press Jump)] 0.25
      assertBool "hit the wall" (any (\p -> p.vel.z > 0) states || (atEnd states).pos.z > -4)
      check "speed kept" (>= 0.7 * speed) (norm (horizontal (atEnd states).vel))
  , testCase "air_turn_keeps_speed" $ do
      let (level, start) = falling (V3 0 0 (-runSpeed))
          states = runFrom level start (at 0 (Press Forward) : [lookAt t (t / 500 * 90) 0 Look | t <- [10, 20 .. 500]]) 0.8
      check "never faster than running" (<= runSpeed + 1e-9) (highest [norm (horizontal p.vel) | p <- states])
      check "now moving left" (< -(0.9 * runSpeed)) (atEnd states).vel.x
  , testCase "fast_air_turn" $ do
      let (level, start) = falling (V3 0 0 (-14.3))
          final = horizontal (atEnd (runFrom level start{boost = boostTime, boostKept = True} [lookAt 0 (-1) 0 (Press StrafeLeft)] 0.5)).vel
      check "speed kept" ((< 1e-6) . abs . subtract 14.3) (norm final)
      check "about 70 degrees per second" (\turned -> turned > radians 25 && turned < radians 50) (atan2 (-final.x) (-final.z))
  , -- Logged: two ticks on the ground after a fast landing, with forward held.
    testCase "fast_landing_slows_down" . forM_ [(15.882, 10.365), (9.933, 6.327)] $ \(before, logged) -> do
      let level = safeScene [] []
          start = (placed level 0){vel = V3 0 0 (-before), grounded = True}
      check ("from " <> show before <> " to " <> show logged) ((< 0.01) . abs . subtract logged) (norm (atTime tickDt (runFrom level start [at 0 (Press Forward)] 0.1)).vel)
  , -- Logged: 90/1024 m per tick at the run speed.
    testCase "moves_on_a_grid" $ do
      let end = atEnd (run (safeScene [] []) [at 0 (Press Forward)] 1)
          next = tickPlayer (safeScene [] []) [] end
      check "one tick of running" ((< 1e-9) . abs . subtract (90 / 1024)) (hdist end.pos next.pos)
  , -- Logged: at 15 mm above the ground a falling player has landed, at 17 mm not yet.
    testCase "ground_catches_from_above" $ do
      let level = safeScene [] []
          lands height = (tickPlayer level [] (placed level (V3 0 (height + 6 * tickDt) 0)){vel = V3 0 (-6 + gravity * tickDt) 0}).grounded
      assertEqual "15 and 17 mm" [True, False] (map lands [0.015, 0.017])
  , -- Logged: pressing jump in a fast fall throws the player up a little.
    testCase "glide_catches_a_fast_fall" . forM_ [(11.66, -20.47, 2.81), (17.12, -19.13, 6.2), (17.83, -16.66, 2.49)] $ \(over, fall, logged) -> do
      let (level, start) = falling (V3 0 fall (-over))
      check ("from " <> show fall <> " to " <> show logged) ((< 0.05) . abs . subtract logged) (tickPlayer level [at 0 (Press Jump)] start).vel.y
  ]
  where
    falling vel = let level = scene [] [] [0] in (level, (placed level (V3 0 50 0)){vel})
    staysPut poly from height = do
      let level = (safeScene [(Ground, poly)] []){checkpoints = [circle 1000 Unlimited (V3 0 height 0)]}
          states = runFrom level (placed level from) [] 10
          final = atEnd states
      check "standing on it" (> height) final.pos.y
      assertBool "grounded" final.grounded
      check "not sliding" (< 1e-9) (norm (final.pos - (atTime 1 states).pos))

gaTests :: [TestTree]
gaTests =
  [ testCase "camera_end_window" $ do
      let flight looks = takeWhile flying (run (safeScene [] [V3 0 8 (-25)]) ([at 0 (Press Forward), lookAt 0 0 15 (Press GA)] ++ looks) 4)
          plain = flight []
          pull = length (takeWhile pulling plain)
          late = fromIntegral pull * tickMs
          sideways = flight [lookAt late 90 15 Look]
          arrival = (.pos) . atEnd
      assertBool "GA stops pulling before it ends" (pull > 0 && pull < length plain)
      check "no effect while GA pulls" (< 1e-6) (norm (arrival (flight [lookAt 100 90 70 Look, lookAt (late - 20) 0 15 Look]) - arrival plain))
      check "a late look turns the flight" (> 0.7) (abs (arrival sideways - arrival plain).x)
      assertBool "never up or down" (map (.pos.y) sideways == map (.pos.y) plain)
      assertBool "pitch does nothing" (map (.pos) (flight [lookAt late 90 70 Look]) == map (.pos) sideways)
  , testCase "no_steering_in_ga" $ do
      let path events = [p.pos | p <- run (safeScene [] [V3 0 6 (-25)]) (lookAt 0 0 12 (Press GA) : events) 1.2, flying p]
      assertEqual "same path" (path []) (path [lookAt 200 0 12 (Press StrafeRight)])
  , testCase "ga_buffer" $ do
      let states middle = run (safeScene [] [V3 0 5 (-15)]) ([lookAt 0 90 0 (Press GA)] ++ middle ++ [lookAt 300 0 15 Look]) 1
      assertEqual "starts on the look" (floor (0.3 * simRate)) (length (takeWhile (not . flying) (states [])))
      assertBool "not after letting go" (not (any flying (states [lookAt 100 90 0 (Release GA)])))
  , -- Logged: GA stops 3.7 m before a crystal on the player's level, and right at one 10 m
    -- up, 0.5 m above its middle. Then the player falls.
    testCase "ga_stops_where_overwatch_does" . forM_ [(0, 3.7), (10, 0)] $ \(height, short) -> do
      let crystal = V3 0 (standHeight / 2 + height) (-20)
          states = run (safeScene [] [crystal]) [Event 0 0 (atan2 height 20) (Press GA)] 3
      check "where Overwatch does" ((< 0.2) . norm . subtract (V3 0 0.5 short)) (centre (atEnd (filter pulling states)) - crystal)
      check "then falls" (< 0.01) (atEnd states).pos.y
  , -- The stop is 0.5 m above the crystal, which would put the player's head in the roof.
    testCase "ga_arrives_under_a_roof" $ do
      let crystal = V3 0 4.5 (-20)
          states = run (safeScene [(Ground, box (V3 0 6 (-20)) (V3 10 0.5 10))] [crystal]) [Event 0 0 (atan2 (crystal.y - standHeight) 20) (Press GA)] 4
      check "touches the roof" (> 5.49) (highest [(centre p).y + standHeight / 2 | p <- states])
      check "then falls" (< 0.01) (atEnd states).pos.y
  , testCase "ga_touching_ground_is_safe" $ do
      let states = run (scene [ground] [V3 0 0.1 (-20)] [0, V3 0 0 (-60)]) [at 0 (Press GA)] 1.3
          flight = filter flying states
      assertBool "touched the ground while flying" (any (.grounded) flight)
      assertBool "no death during the flight" (all ((== 0) . (.deaths)) (take (length flight + 1) states))
  , -- Logged for a flight that lands before the end, and for one that doesn't.
    testCase "ga_ends_0.35_s_after_arriving" $ do
      let window target = length (dropWhile pulling (takeWhile flying (run (safeScene [] [target]) [lookAt 0 0 10 (Press GA)] 3)))
      map window [V3 0 (standHeight / 2) (-20), V3 0 8 (-20)] @?= [22, 22]
  , -- Logged: which targets up close GA starts for, by height and distance.
    testCase "no_ga_from_too_close" $ do
      let starts (y, z) = any flying (run (safeScene [] [V3 0 (standHeight / 2 + y) (-z)]) [lookAt 0 0 (atan2 y z * 180 / pi) (Press GA)] 0.5)
      map starts [(0, 3.8), (0, 4.2), (2, 2.9), (4, 1.5)] @?= [False, True, False, True]
  , -- Logged: the distance to a level target, and how far beside or below it the player can look.
    testCase "ga_facing_matches_overwatch" . forM_ [(5, 17.7, 0), (8, 15.7, 0), (20, 13.4, 0), (29, 13, 0), (20, 0, -16.2)] $ \(z, yaw, pitch) -> do
      let faces off = canGa level (newPlayer level){Sim.yaw = radians (yaw + signum yaw * off), Sim.pitch = radians (pitch + signum pitch * off)}
          level = safeScene [] [V3 0 (standHeight / 2) (-z)]
      map faces [-0.3, 0.3] @?= [True, False]
  , testCase "ga_limit" $ do
      let level = (scene [ground] [V3 0 4 (-12), V3 0 4 (-40)] []){checkpoints = [circle 1000 (Uses 1) 0, circle 3.5 (Uses 1) (V3 0 0 (-5000))]}
          inputs = [lookAt 100 0 8 (Press GA), lookAt 600 0 0 (Release GA), lookAt 2300 0 3 Look, lookAt 2310 0 3 (Press GA)]
          gas orbs = length [() | (a, b) <- steps (run level{orbs} inputs 3), not (flying a), flying b]
      assertEqual "one GA without a refresh" 1 (gas [])
      assertEqual "a second GA after a refresh" 2 (gas [orb Refresh 1.5 (V3 0 4 (-9))])
  , testCase "orbs_leave_the_cooldown" $ do
      let states orbs = run (safeScene [] [V3 0 4 (-12)]){orbs} [lookAt 0 0 8 (Press GA), lookAt 500 0 20 (Press Jump)] 4
          cooldowns = map (.cooldown) . states
      forM_ [("in GA", V3 0 1.5 (-4)), ("in the sling", V3 0 4 (-9))] $ \(name, place) -> do
        let with = [orb Refresh 1 place]
        assertBool ("picked up " <> name) (not (null (atEnd (states with)).collected))
        assertEqual name (cooldowns []) (cooldowns with)
  ]

crouchTests :: [TestTree]
crouchTests =
  [ testCase "crouch_moves_nothing" $ do
      let states = drop 10 (run (spot []) [at 500 (Press Crouch), at 1000 (Release Crouch)] 2)
          eyes = [(eyePos p).y | p <- states]
      assertBool "the feet stay put" (all (\p -> norm p.pos < 1e-3 && norm p.vel < 1e-6) states)
      check "the eyes ease down 0.44 m" ((< 0.01) . abs . subtract 0.44) (highest eyes - lowest eyes)
      check "and back up" ((< 0.01) . abs) (highest eyes - lastOr 0 eyes)
  , -- Logged: a plain GA climbs steadily to 0.51 m. A crouch GA stays on the floor for
    -- about 0.4 s, then pops up to 1.14-1.24 m whatever the timing.
    testCase "crouch_ga_matches_overwatch" $ do
      let early events = lastOr 0 (take (round (0.35 * simRate)) (heights events))
          peak events = highest [p.pos.y | p <- run (spot []) events 4]
      check "plain climbs" (> 0.25) (early plain)
      check "plain peaks at 0.51 m" ((< 0.05) . abs . subtract 0.51) (peak plain)
      check "crouch skims the floor" (< 0.05) (early (crouched 48))
      check "crouch pops up at the end" (all ((< 0.15) . abs . subtract 1.19)) (map (peak . crouched) [16, 24 .. 56])
  , -- Only a fresh crouch bends the flight: from a settled one GA flies like a plain GA.
    testCase "crouch_window" $ do
      let bends = [highest (zipWith (\a b -> abs (a - b)) (heights plain) (heights (crouched gap))) | gap <- [0, 16, 48, 100, 200, 900]]
      check "together bends it" (all (> 0.2) . take 3) bends
      check "less and less" (all (uncurry (>=)) . steps . drop 2) bends
      check "a settled crouch does nothing" (< 0.01) (lastOr 1 bends)
  , testCase "crouch_walks_backwards_as_fast" $ do
      let walked key = hdist 0 (atEnd (run (safeScene [] []) [at 0 (Press Crouch), at 200 (Press key)] 1.2)).pos
      check "same way" (< 1e-6) (abs (walked Back - walked Forward))
  , testCase "reverse_crouch_ga" $
      check "higher" (> highest (heights plain) + 0.2) (highest (heights [lookAt 500 0 3 (Press Crouch), lookAt 1452 0 3 (Release Crouch), lookAt 1500 0 3 (Press GA)]))
  , testCase "crouch_ga_under_doorframe" $ do
      let farthest events = highest [-p.pos.z | p <- run (spot [(Ground, box (V3 0 2.7 (-4)) (V3 5 1.2 0.2))]) events 4]
      check "plain is blocked" (< 4) (farthest plain)
      check "crouch passes" (> 7) (farthest (crouched 48))
  , testCase "no_crouch_in_the_air" $ do
      let states = run (safeScene [] []) [at 100 (Press Jump), at 200 (Press Crouch)] 0.4
      assertBool "in the air" (not (atTime 0.21 states).grounded)
      assertBool "not crouched" (not (any (.crouched) states))
  ]
  where
    -- The spot of the Workshop log: GA stops 8.35 m away and 0.5 m up.
    spot solids = safeScene solids [V3 0 (standHeight / 2) (-12.05)]
    -- GA at 1.5 s, with crouch pressed so many ms before.
    plain = [lookAt 1500 0 3 (Press GA)]
    crouched gap = [lookAt (1500 - gap) 0 3 (Press Crouch), lookAt 1500 0 3 (Press GA), lookAt 1600 0 3 (Release Crouch)]
    -- Of the feet, while GA pulls.
    heights events = [p.pos.y | p <- run (spot []) events 4, pulling p]

launchTests :: [TestTree]
launchTests =
  [ testCase "slingshot_basic" $ do
      let states = run slingScene slingScript 4
      assertBool "GA started" (any flying states)
      assertEqual "deaths" 0 (atEnd states).deaths
      assertEqual "reached the checkpoint" 1 (atEnd states).checkpoint
  , testCase "slingshot_basic timing window" $ do
      let lands late = (atEnd (run slingScene [if e.evTime `elem` [640, 650] then e{evTime = e.evTime + late} else e | e <- slingScript] 4)).checkpoint == 1
      check "a window wider than 50 ms" ((>= 3) . length) (filter lands [-200, -175 .. 300])
  , testCase "hold_after_launch" $ do
      let reach events = highest [hdist p.pos 0 | p <- run (safeScene [] [V3 0 12 (-10)]) ([lookAt 0 0 45 (Press GA), at 500 (Press Jump)] ++ events) 3, p.pos.y > 0.01 || p.vel.y /= 0]
      check "holding goes clearly farther" (> 1.15 * reach [at (500 + 2 * tickMs) (Release GA)]) (reach [])
  , -- Logged: letting go of GA after a launch is final.
    testCase "pressing_ga_again_keeps_no_speed" $ do
      let flight events = map (.pos) (run (safeScene [] [V3 0 12 (-10)]) ([lookAt 0 0 45 (Press GA), at 500 (Press Jump), at 700 (Release GA)] ++ events) 2)
      flight [at 800 (Press GA)] @?= flight []
  , testCase "ga_pressed_during_a_boost_keeps_the_next_launch_fast" $ do
      let events = [lookAt 0 0 25 (Press GA), lookAt 300 0 80 (Press Jump), at 330 (Release Jump), at 400 (Release GA), lookAt 600 0 25 (Press GA), lookAt 3300 0 17 (Press Jump)]
          speeds = [norm (horizontal p.vel) | p <- drop (round (3.31 * simRate)) (run (safeScene [] [V3 0 12 (-25)]) events 5), p.boost > 0]
      check "launched above the running speed" (> runSpeed + 2) (lastOr 0 (take 1 speeds))
      check "keeps its speed" (< 1e-9) (highest speeds - lowest speeds)
  , testCase "a_toggled_ga_launches_as_far" $ do
      let states let' = run (safeScene [] [V3 0 12 (-10)]) ([lookAt 0 0 45 (Press GA), at 500 (Press Jump)] <> [at (500 + 2 * tickMs) LetGoGa | let']) 5
      assertEqual "same flight" (map (.pos) (take 150 (states False))) (map (.pos) (take 150 (states True)))
      assertBool "GA isn't held" (Set.notMember GA (atEnd (states True)).held)
  , testCase "late_sling_gain" $ do
      let speed t = norm (fromMaybe 0 (listToMaybe [p.vel | p <- run (safeScene [] [V3 0 8 (-25)]) [lookAt 0 0 15 (Press GA), lookAt t 0 15 (Press Jump)] 3, p.boost > 0]))
      check "later launches are stronger" (all (uncurry (<=)) . steps) (map speed [300, 500 .. 1100])
  , -- Logged: the charge, the pitch and the speed.
    testCase "launch_speeds_match_overwatch" . forM_ [(0.31, 0, 12.86), (0.31, 88, 13.648), (0.71, 0, 15.26), (0.71, 45, 16.356), (0.71, 88, 17.403), (1, 30, 18.146), (1, -75, 19.865), (1, 90, 20.4)] $ \(charge, pitch, logged) ->
      check (show logged <> " at " <> show pitch <> " degrees") ((< 0.001) . abs . subtract logged) (norm (launchVelocity charge (dirOf 0 (radians pitch))))
  , -- Logged: GA stays active for a moment on the ground, and a launch out of the ground is no landing.
    testCase "launches_from_the_ground" $ do
      let ga target events = run (safeScene [] [target]) (at 0 (Press GA) : events) 1.5
          landed = length (takeWhile (not . (.grounded)) (drop 2 (ga (V3 0 0.9 (-8)) []))) + 4
          late = ga (V3 0 0.9 (-8)) [lookAt (fromIntegral landed * tickMs) 0 10 (Press Jump)]
          speeds = [norm (horizontal p.vel) | p <- ga (V3 0 0.1 (-20)) [lookAt 900 0 10 (Press Jump)], p.boost > 0.5]
      check "still launches" (> 14.5) (highest [norm p.vel | p <- drop landed late])
      check "keeps its speed" (< 1e-9) (highest speeds - lowest speeds)
  , testCase "superjump_vs_upward_sling" $ do
      let peak key t = highest [p.pos.y | p <- run (safeScene [] [V3 0 6 (-25)]) [lookAt 0 0 12 (Press GA), lookAt t 0 89 (Press key)] 4]
          superjumps = map (peak Crouch) [200, 600, 1000]
      check "higher when charged" (and . drop 1 . zipWith (>) superjumps) (map (peak Jump) [200, 600, 1000])
      check "grows with charge" (all (uncurry (<)) . steps) superjumps
  , testCase "backwards_sling" $ do
      let sling keys pitch = fromMaybe 0 $ listToMaybe [p.vel | p <- run (safeScene [] [V3 0 8 (-25)]) ([lookAt 0 0 15 (Press GA)] <> [lookAt 500 0 15 (Press key) | key <- keys] <> [lookAt 600 0 pitch (Press Jump)]) 1, p.boost > 0]
          (forward, back) = (sling [] 0, sling [Back] 0)
      check "the opposite way, and slower" (near (backwardsSling *^ V3 (-forward.x) forward.y (-forward.z))) back
      check "looking down launches up" (> 12) (sling [Back] (-80)).y
      assertBool "with forward held too it goes forward" (near forward (sling [Forward, Back] 0))
  , testCase "cancel_launches" $ do
      let states key late = run (safeScene [] [V3 0 8 (-25)]) ([lookAt 100 0 15 (Press GA)] <> [lookAt 600 0 20 (Release GA) | late >= 0] <> [lookAt (600 + max 0 late) 0 20 (Press key)]) 1
          launched key late = listToMaybe [p.vel | p <- states key late, p.boost > 0]
      normal <- maybe (assertFailure "no launch") pure (launched Jump (-1))
      forM_ [0, 16, 32] $ \late -> do
        check "a slingshot, slower over the ground" (maybe False (near (withY normal.y (cancelKept *^ horizontal normal)))) (launched Jump late)
        assertEqual "a superjump as high" (launched Crouch (-1)) (launched Crouch late)
      assertEqual "not any later" Nothing (launched Jump 48)
      assertBool "keeps the bhop" (atEnd (states Jump 0)).bhopStored
  , testCase "no_superjump_after_releasing_ga" $ do
      let states = drop 40 (run (safeScene [] [V3 0 6 (-25)]) [lookAt 0 0 12 (Press GA), lookAt 600 0 12 (Release GA), lookAt 660 0 89 (Press Crouch)] 1.5)
      assertBool "no crouch in the air" (not (any (\p -> p.crouched && not p.grounded) states))
      check "no upward launch" (< 12) (highest [p.vel.y | p <- states])
  , testCase "propjump_height" $ do
      -- Beam a crystal, step behind a wall, GA into the wall, crouch on contact.
      let level = safeScene [(Ground, box (V3 4 4 (-5)) (V3 2.5 4 0.3))] [V3 3 3 (-12)]
          states = run level [lookAt 0 (-14) 6 (Press Beam), lookAt 10 (-23) 0 (Press StrafeRight), lookAt 500 (-23) 0 (Release StrafeRight), at 520 (Press GA), at 1200 (Press Crouch)] 3
          contact = atTime (1.19 - tickDt) states
      assertBool "beam attached" (isJust (atTime 0 states).beam)
      assertBool "pushing into the wall in GA" (flying contact && hdist contact.pos (V3 3 0 (-4.2)) < 1)
      check "charged on contact" (> Just 0) (chargeOf . (.gaTime) <$> contact.ga)
      check "large vertical gain" (> 4) (highest [p.pos.y | p <- states])
  , testCase "air_control_after_launch" $ do
      let sideways events = (atEnd (run (safeScene [] [V3 0 6 (-25)]) ([lookAt 0 0 12 (Press GA), lookAt 600 0 20 (Press Jump), lookAt 700 0 20 (Release GA)] ++ events) 1.6)).pos.x
      check "steers" (> 2) (sideways [lookAt 710 0 20 (Press StrafeRight)] - sideways [])
  , testCase "ga_held_through_a_launch" $ do
      let launched = [at 0 (Press GA), lookAt 500 180 60 (Press Jump), lookAt 700 0 (-10) Look]
          starts events = [i | (i, (a, b)) <- zip [1 :: Int ..] (steps (run (safeScene [] [V3 0 1 (-25)]) events 5)), not (flying a), flying b]
      check "after the boost and the cooldown" (any ((< 0.05) . abs . subtract (0.5 + boostTime + gaCooldown) . (* tickDt) . fromIntegral) . take 1) (starts launched)
      assertEqual "not after a respawn" [] (starts (launched ++ [at 1000 Respawn]))
  ]
  where
    slingScene = scene [ground] [V3 3 4 (-16)] [0, V3 0 0 (-34)]
    slingScript = [lookAt 0 (-10) 5 Look, lookAt 10 (-10) 5 (Press GA), lookAt 640 0 10 Look, lookAt 650 0 10 (Press Jump), lookAt 1100 0 10 (Release GA)]

bhopTests :: [TestTree]
bhopTests =
  [ -- Walk off a ledge, press and hold jump in the air through the landing.
    testCase "bunnyhop_speed" $ do
      let level = (safeScene [(Ground, box (V3 0 1 0) (V3 2 1 2))] []){checkpoints = [circle 1000 Unlimited (V3 0 2 0)]}
          states = run level [at 0 (Press Forward), at 700 (Press Jump)] 3
          landing = length (takeWhile (\(a, b) -> a.vel.y >= 0 || b.vel.y <= 0) (steps states))
          speed i = norm (horizontal (atEnd (take (i + 1) states)).vel)
      check "speed kept" (>= 0.9 * speed landing) (speed (landing + 3))
      assertBool "without jump held, no hop" (all (\p -> p.vel.y <= 0) (run level [at 0 (Press Forward)] 2))
  , testCase "ga_cancel_bhop" $ do
      let states = run (course []) cancelled 3.5
          hops = landingJumps states
      assertBool "bhopped on landing" (not (null hops))
      assertEqual "the feedback comes on that tick only" (take 1 hops) [i | (i, (a, b)) <- zip [0 ..] (steps states), bhopped a b]
      assertEqual "no death on that landing" [0] [(atEnd (take (i + 2) states)).deaths | i <- take 1 hops]
  , testCase "one_bhop_only" $ do
      let states = run (course []) cancelled 6
      assertEqual "one bhop" 1 (length (landingJumps states))
      assertBool "the landing after it is a death" ((atEnd states).deaths >= 1)
  , testCase "jump_before_ga_no_bhop" $ do
      let states = run (course []) [lookAt 300 0 8 (Press Jump), lookAt 400 0 8 (Press GA), lookAt 800 0 8 (Release GA)] 3.5
      assertEqual "no bhop" [] (landingJumps states)
      assertBool "no bhop feedback for a jump off the ground" (not (any (uncurry bhopped) (steps states)))
      assertBool "died on landing" ((atEnd states).deaths >= 1)
  , -- Logged: landings less than a second after a slingshot, with jump held.
    testCase "no_bhop_while_ga_is_held_after_a_launch" $ do
      let hops release = length (landingJumps (run (safeScene [] [V3 0 0.9 (-20)]) ([at 100 (Press GA), lookAt 500 0 (-30) (Press Jump)] <> [at 600 (Release GA) | release]) 1.4))
      map hops [False, True] @?= [0, 1]
  , testCase "a_toggled_ga_bhops_as_far" $ do
      -- Let go by the game after the launch, or by the player a tick before the landing: one tick of the drain.
      let states = run (safeScene [] [V3 0 0.9 (-20)]) . ([at 100 (Press GA), lookAt 500 0 (-30) (Press Jump)] <>)
          toggled = states [at (500 + tickMs) LetGoGa] 1.4
          landing = fromIntegral (length (takeWhile (not . uncurry bhopped) (steps toggled)))
          held = states [at ((landing + 0.1) * tickMs) (Release GA)] 1.4
      map (length . landingJumps) [toggled, held] @?= [1, 1]
      check "about as fast" ((< 0.15) . abs) (norm (atEnd toggled).vel - norm (atEnd held).vel)
  , -- Starts in the air without a bhop. The end of the GA dips to the ground, which kills.
    testCase "cancel_superjump_regains_the_bhop" $ do
      let states keys = runFrom dip (placed dip (V3 0 1 0)) (lookAt 20 0 5 (Press GA) : keys) 12
          touch = length (takeWhile (not . (.grounded)) (states []))
          tried early late = states [at (tickMs * (fromIntegral (touch + k) + 0.5)) key | (k, key) <- [(-early, Release GA), (late - early, Press Crouch), (late - early + 2, Press Jump)]]
          results early late = let ps = tried early late in (length (filter (uncurry bhopped) (steps ps)), (atEnd (take (touch + 21) ps)).deaths)
      map (uncurry results) [(-1, 0), (-1, 2), (1, 2)] @?= [(1, 0), (1, 0), (1, 0)]
      assertEqual "not from high above the ground" (0, 0) (results 12 0)
      check "without the superjump the ground kills" (> 0) (atEnd (states [at (tickMs * fromIntegral (touch + 2)) (Release GA)])).deaths
  , -- The same dip. Only a jump that is let go in the next tick brings the bhop back, and only off the ground.
    testCase "one_tick_sling_regains_the_bhop" $ do
      let states keys = runFrom dip (placed dip (V3 0 1 0)) (lookAt 20 0 5 (Press GA) : keys) 12
          touch = length (takeWhile (not . (.grounded)) (states []))
          stored late keys = (atEnd (take (touch + late + 12) (states [at (tickMs * (fromIntegral (touch + late + k) + 0.5)) key | (k, key) <- keys]))).bhopStored
          sling held = [(0, Press Jump), (held, Release Jump)]
      map (stored 1 . sling) [0, 1, 2, 10] @?= [True, True, False, False]
      assertBool "not in the air before the ground" (not (stored (-3) (sling 1)))
      assertBool "not with a superjump" (not (stored 1 [(0, Press Crouch), (1, Release Crouch)]))
      assertBool "not by touching the ground alone" (not (any (.bhopStored) (takeWhile ((== 0) . (.deaths)) (states []))))
  , testCase "no_bhop_from_slippery" $ do
      let hops solids = length (filter (uncurry bhopped) (steps (run (course solids) (cancelled <> [lookAt 1000 0 8 (Press Forward)]) 6)))
      assertEqual "a slippery slab stores no bhop" (hops []) (hops [(Slippery, box (V3 0 0.25 (-21.25)) (V3 3 0.25 1.75))])
  ]
  where
    course solids = scene (ground : solids) [V3 0 3 (-16)] [0, V3 0 0 (-80)]
    dip = (course []){crystals = [Crystal (V3 0 0.9 (-18)) (Turn 0 0)]}
    -- GA from the start circle, cancel, and press jump well after (not a launch).
    cancelled = [lookAt 300 0 8 (Press GA), lookAt 800 0 8 (Release GA), lookAt 1000 0 8 (Press Jump)]
    landingJumps states = [i | (i, (a, b)) <- zip [0 :: Int ..] (steps states), a.pos.z < -4, a.vel.y < 0, b.vel.y > 0, not (flying b)]

checkpointTests :: [TestTree]
checkpointTests =
  [ -- Also for a GA that is still active when it lands there.
    testCase "checkpoint_resets_cooldown" $ do
      let states releases = run (scene [ground] [V3 0 0.9 (-12)] [0, V3 0 0 (-9), V3 0 0 (-60)]) (lookAt 100 0 3 (Press GA) : releases) 2
          reached s = [(a, b) | (a, b) <- steps s, b.checkpoint > a.checkpoint]
          held = states []
      assertEqual "reached during the GA" [True] [flying b | (_, b) <- reached held]
      assertBool "the GA ended" (not (all flying (dropWhile (not . flying) held)))
      assertEqual "no cooldown after it" 0 (highest [p.cooldown | p <- held, not (flying p)])
      assertEqual "reached on cooldown" [(True, 0)] [(a.cooldown > 0, b.cooldown) | (a, b) <- reached (states [lookAt 400 0 3 (Release GA)])]
  , testCase "not_below_or_above_a_checkpoint" $ do
      let platform = box (V3 0 6 (-6)) (V3 3 0.3 3)
          level height = (scene [ground, (Ground, platform)] [] []){checkpoints = [circle 4 Unlimited 0, circle 3 Unlimited (V3 0 height (-6))]}
          lands height y = (atEnd (runFrom (level height) (placed (level height) (V3 0 y (-6))) [] 0.5)).checkpoint
      assertEqual "on the platform, under it" [1, 0] [lands 6.3 6.5, lands 6.3 0.2]
      assertEqual "on the ground, on the roof" [1, 0] [lands 0 0.2, lands 0 6.5]
  , testCase "a_fall_beside_a_pillar_returns_you" $ do
      level <- parsed (testMap [] [])
      let fallen = atEnd (runFrom level (placed level (V3 0 0 3)) [] 1.5)
      assertEqual "died" 1 fallen.deaths
      assertBool "back on the pillar" (hdist fallen.pos 0 < 0.1 && fallen.grounded)
      let finished = atEnd (run level{checkpoints = level.checkpoints <> [circle 1 Unlimited (V3 0 0 (-1.5))]} [at 0 (Press Forward)] 3)
      assertEqual "no deaths in free mode" (0, True) (finished.deaths, isJust finished.finishedAt)
      assertBool "but it returns the player" (finished.pos.y >= level.abyss)
  , testCase "respawn_key" $ do
      let final = atEnd (run threeCircles [at 0 (Press Forward), at 1000 Respawn] 1.01)
      assertEqual "reached the second checkpoint" 1 final.checkpoint
      assertEqual "not a death" 0 final.deaths
      assertBool "back at it" (hdist final.pos (V3 0 0 (-6)) < 0.2)
      assertBool "the timer kept running" (final.ticks >= round simRate)
  , testCase "timer_resets_on_first_section" $
      check "restarted" (<= round (0.2 * simRate)) (atEnd (run threeCircles [at 500 Respawn] 0.6)).ticks
  , testCase "required_orb_resets" $ do
      let walk orbAt = run (scene [ground] [] [0, V3 0 0 (-6), V3 0 0 (-60)]){orbs = [orb (RequiredFor 1) 1 orbAt]} [at 0 (Press Forward)] 1.2
          without = walk (V3 20 1 0)
          with = walk (V3 0 1 (-3))
      assertBool "reset without the orb" (any (\p -> p.deaths >= 1) without)
      assertBool "never reached it" (all (\p -> p.checkpoint == 0) without)
      assertEqual "notice shows 0/1" (Just (0, 1)) (listToMaybe [(n.orbsHave, n.orbsNeed) | Just n <- map (.orbNotice) without])
      assertBool "reached with the orb" (any (\p -> p.checkpoint == 1) with)
      assertBool "no notice with the orb" (all (isNothing . (.orbNotice)) with)
  , -- The player no longer touches the first orbs when they finish.
    testCase "only_active_orbs" $ do
      let level = (scene [ground] [] [0, V3 0 0 (-6.9)]){orbs = [(orb Refresh 0.5 (V3 0 1 z)){orbSection} | (z, orbSection) <- [(-1, 1), (-2.2, 0), (-8, 0), (-10, 1)]]}
          states = run level [at 0 (Press Forward)] 3
      assertEqual "the first section's, then all in free mode" [[], [1], [], [2], [2, 3]] (map (toList . head) (NonEmpty.group (map (.collected) states)))
  , testCase "free_mode_after_finish" $ do
      let level = (scene [ground] [] []){checkpoints = map (circle 3.5 (Uses 1)) [0, V3 0 0 (-6)]}
          states = run level [at 0 (Press Forward), at 3500 Respawn] 4
          final = atEnd states
      assertBool "finished" (isJust final.finishedAt)
      assertBool "walked far past the finish" (any (\p -> p.grounded && hdist p.pos (V3 0 0 (-6)) > 6) states)
      assertEqual "no deaths" 0 final.deaths
      assertEqual "unlimited GA, also after R" Unlimited final.gaLeft
  , testCase "skipping_pauses_the_run" $ do
      let states = run threeCircles [at 0 (Press Forward), at 800 (Release Forward), at 1000 (Skip 1), at 2000 (Skip (-1))] 2.5
          (before, later) = break (isJust . (.skippedFrom)) states
          (skipped, resumed) = span (isJust . (.skippedFrom)) later
      assertEqual "checkpoints" [0, 1, 2, 1] (map head (NonEmpty.group (map (.checkpoint) states)))
      assertEqual "the timer stood still" [(atEnd before).ticks] (map head (NonEmpty.group (map (.ticks) skipped)))
      assertEqual "and went on" ((atEnd before).ticks + length resumed) (atEnd resumed).ticks
  , testCase "skipping_back_and_playing_on" $ do
      let states = run threeCircles [at 0 (Press Forward), at 1000 (Skip (-1)), at 1000 (Skip (-1))] 2.2
          final = atEnd states
      assertBool "skipped" (any (isJust . (.skippedFrom)) states)
      assertEqual "back in the run" (1, True) (final.checkpoint, isNothing final.skippedFrom)
  , testCase "skipped_runs_dont_count" $ do
      let level = (scene [ground] [] []){checkpoints = map (circle 2 (Uses 1)) [0, V3 0 0 (-10), V3 0 0 (-13)]}
          states = run level [at 0 (Press Forward), lookAt 1000 90 0 (Skip 1), at 1800 Look] 3
          final = atEnd states
          died = (atEnd (takeWhile (isNothing . (.skippedFrom)) states)).deaths
          returned = atEnd (runFrom level final [at 0 (Skip (-1)), at 0 (Skip (-1)), at 0 (Release Forward)] 0.1)
      assertBool "died before and after skipping" (0 < died && died < final.deaths)
      assertBool "in free mode at the end" (isJust final.finishedAt)
      assertBool "still not in the run" (isJust final.skippedFrom)
      assertEqual "back in the run" (0, died, True, True) (returned.checkpoint, returned.deaths, isNothing returned.finishedAt, isNothing returned.skippedFrom)
  ]
  where
    threeCircles = scene [ground] [] [0, V3 0 0 (-6), V3 0 0 (-40)]

crystalTests :: [TestTree]
crystalTests =
  [ testCase "crystals_have_no_collision" $ do
      let level = scene [] [V3 0 1 (-6)] [0]
          fly crystals = map (.pos) (runFrom level{crystals} (newPlayer level){vel = V3 0 5 (-15)} [] 0.8)
      assertBool "flew past the crystal" (any ((< -8) . (.z)) (fly level.crystals))
      assertEqual "as if it wasn't there" (fly []) (fly level.crystals)
  , testCase "one_crystal_moves" $ do
      let place x k n = Crystal (V3 x 4 0) (Turn k n)
          level =
            (scene [ground] [] [0, V3 0 0 (-6), V3 0 0 (-12), V3 0 0 (-60)])
              { crystals = [place 1 0 0, place 2 1 0, place 3 1 1]
              , orbs = [(orb Refresh 0.5 (V3 0 1 (-8))){orbSection = 1}]
              }
          states = run level [at 0 (Press Forward), at 1450 Respawn] 3
      -- Start, checkpoint 2, its orb, R, the orb again; checkpoint 3 has no place of its own.
      assertEqual "places in order" [1, 2, 3, 2, 3] (map head (NonEmpty.group [round c.x :: Int | [c] <- map (activeCrystals level) states]))
      assertEqual "went on to checkpoint 3" 2 (atEnd states).checkpoint
  , testCase "each_player_has_a_crystal" $ do
      let level = (scene [ground] [] [0, V3 0 0 (-6), V3 0 0 (-60)]){crystals = [Crystal earlier (Turn 0 0), Crystal later (Turn 1 0)]}
          (earlier, later) = (V3 0 4 (-8), V3 0 4 (-20))
          -- The first player walks to the next checkpoint; the second beams and waits.
          inputs = [[at 0 (Press Forward)], [lookAt 0 0 15 (Press Beam)]]
          players = [atEnd (run level events 1) | events <- inputs]
      assertEqual "crystals" [[later], [earlier]] (map (activeCrystals level) players)
      assertEqual "the waiting player's beam" [False, True] (map (isJust . (.beam)) players)
  , -- A GA flies to the place it targeted, also when it goes through an orb that moves the crystal.
    testCase "ga_keeps_its_goal" $ do
      let level places = (safeScene [] places){orbs = [orb Refresh 1 (V3 0 2 (-6))]}
          both = [V3 0 4 (-20), V3 15 4 0]
          fly places = run (level places) [lookAt 0 0 8 (Press GA)] 1
      assertBool "the crystal moved in flight" (any (\p -> flying p && activeCrystals (level both) p == drop 1 both) (fly both))
      assertEqual "same path as without the move" (map (.pos) (fly (take 1 both))) (map (.pos) (fly both))
  , testCase "beam_follows_crystal" $ do
      let far = V3 12 4 0
          level = (safeScene [] [V3 0 4 (-12), far]){orbs = [orb Refresh 0.5 (V3 0 1 (-3))]}
          states = run level [lookAt 0 0 10 (Press Beam), lookAt 10 0 10 (Press Forward), lookAt 1200 0 10 (Press GA)] 1.7
      assertBool "the crystal moved" (any (\p -> activeCrystals level p == [far]) states)
      assertBool "the beam never broke" (all (isJust . (.beam)) states)
      assertBool "GA flew toward the new place" (flying (atEnd states) && (atEnd states).vel.x > 5)
  , -- A beam already out of range for 1 s breaks 0.5 s later, though an orb moves the
    -- crystal (to another place out of range) in between.
    testCase "beam_timer_runs_on" $ do
      let (start, far) = (V3 0 4 (-40), V3 40 4 0)
          level = (safeScene [] [start, far]){orbs = [orb Refresh 0.5 (V3 0 1 (-1.5))]}
          beamed = takeWhile (isJust . (.beam)) (runFrom level (newPlayer level){beam = Just (start, 1)} [at 0 (Press Forward)] 1)
      assertEqual "the crystal moved while beamed" [[start], [far]] (map (activeCrystals level) [atTime 0 beamed, atEnd beamed])
      check "broke after half a second" ((< 0.02) . abs . subtract 0.5) (fromIntegral (length beamed) * tickDt)
  , testCase "free_mode_crystals" $ do
      let (earlier, later) = (V3 0 4 (-16), V3 10 4 (-6))
          level = scene [ground] [earlier, later] [0, V3 0 0 (-6)]
          states = run level [at 0 (Press Forward), at 1000 (Release Forward), lookAt 1100 (-90) 12 (Press Beam), lookAt 1200 0 12 Look, lookAt 1300 0 12 (Press GA)] 1.5
          final = atEnd states
      assertEqual "one before the finish" [earlier] (activeCrystals level (atTime 0 states))
      assertEqual "all after it" [earlier, later] (activeCrystals level final)
      assertEqual "beam on the second" (Just later) (fst <$> final.beam)
      assertEqual "GA to the first" (Just earlier) ((.gaGoal) <$> final.ga)
  ]

-- | A test for each case, so that they run at the same time.
eachOf :: (Show a) => [a] -> (a -> Assertion) -> [TestTree]
eachOf cases test = [testCase (show c) (test c) | c <- cases]

proceduralTests :: [TestTree]
proceduralTests =
  [ testCase ("every section can be passed the way it was made, map " <> show recipe.mapNumber) $ do
      whole <- maybe (assertFailure "never playable") pure (find playable (buildMap recipe []))
      forM_ (zip [0 ..] (reverse whole.made)) $ \(n, stage) ->
        assertBool (show (n :: Int) <> ": " <> toString (describe stage.route.way)) (stage.route.way.after `elem` launches whole.soFar n stage)
  | recipe <- [defaultRecipe{mapNumber = 2, easiest = 10, hardest = 25}, defaultRecipe{mapNumber = 3, turns = 2, obstacles = 2}, endlessRecipe 4]
  ]
    ++ [ testCase "the tries that worked give the same map again, much faster" $ do
           let recipe = defaultRecipe{easiest = 5, hardest = 20}
               searched = buildMap recipe []
               again = buildMap recipe (concatMap (.tries) (viaNonEmpty last searched))
               shape these = [(map (.cpCentre) m.soFar.checkpoints, map (polyFaces . (.poly)) m.soFar.solids, map (.route) m.made, m.tries) | Just m <- [viaNonEmpty last these]]
           assertBool "the same" (shape searched == shape again)
           assertBool "faster" (length again * 5 < length searched)
       , testCase "infinite mode starts out into the fog, and what it adds later is out of sight" $ do
           let course = [m.soFar.checkpoints | m <- buildMap (endlessRecipe 1) [], playable m, m.steps == 0]
               far a b = norm ((.cpCentre) b - a.cpCentre)
           assertBool "into the fog" (all (> fogFar) [far a b | start <- take 1 course, a <- take 1 start, b <- take 1 (reverse start)])
           assertBool "out of sight" (all (> outOfSight) [far a b | longer <- take 1 (filter ((> lead + 3) . length) course), (a, b) <- zip longer (drop lead longer)])
       , testGroup "a launch works for no longer than the menu says" . eachOf [10, 25] $ \n ->
           forM_ (sectionsFrom 3 n n) $ \(level, stage) ->
             assertBool (toString (describe stage.route.way)) (fromIntegral (length (launches level 0 stage)) * tickMs <= fst (marginsOf defaultRecipe n))
       , testGroup "hard maps use many different jumps" . eachOf [1 .. 4] $ \mapNumber -> do
           let tricks = map (show . (.trick) . snd) (catMaybes (sectionsOf defaultRecipe{sections = 10, easiest = 15, hardest = 25, mapNumber} []))
           assertBool (toString (unlines tricks)) (length (ordNub tricks) >= 7 && all ((== 1) . length) (group tricks))
       , testCase "in hard maps, no other GA gets the orb that is on GA" $
           forM_ (sectionsFrom 8 18 22) $ \(level, stage) ->
             assertEqual (toString (describe stage.route.way)) [] $
               [ start
               | not (leaps stage.route.way.start)
               , start <- [Mparkour.Ways.plain, crouchGa, reverseCrouchGa]
               , start /= stage.route.way.start
               , -- They may touch it when the red bar at it gets them.
               not (null (drop 10 (dropWhile (null . (.collected)) (gaFrom level (standingAt level 0) start))))
               ]
       , testGroup "maps are varied, with short sections that go up and down, and few under a roof" . eachOf [5, 20] $ \n -> do
           let sections = map snd (catMaybes (sectionsOf defaultRecipe{sections = 7, easiest = n, hardest = n} []))
               -- Whether there is something close above the player for most of a flight.
               roofed s = length (filter under flight) * 2 > length flight
                 where
                   flight = concat (drop 1 s.route.trail)
                   under p = any (\poly -> or [distanceTo poly (p + V3 0 y 0) <= 0 | y <- [standHeight, standHeight + 0.5 .. standHeight + 4]]) (map (.poly) s.blocks <> s.red)
               said = toString (unlines (map (describe . (.route.way)) sections))
           assertBool ("roofs: " <> said) (length (filter roofed sections) * 2 < length sections)
           assertBool "up and down" (length (filter (\s -> s.to.cpCentre.y > s.from.cpCentre.y + 1) sections) <= 4)
           assertBool "short" (all (\s -> s.route.seconds - tickDt * fromIntegral (begins s.route.way.start) < 2.8) sections)
       , testCase "sections with an orb beside the checkpoint need the bhop back" $
           forM_ regaining $ \(level, stage) -> do
             let way = stage.route.way
             assertEqual (toString (describe way)) [] $
               [ tick
               | (tick, p) <- pulledBy level 0 stage
               , any (\(yaw, forward, end) -> isJust (arrives (playedKeys level yaw (pitchOf way.move) (launchKeys way.move <> [(0, Press Forward), (forward, Release Forward), (end, Release Jump)]) p{bhopStored = False, grounded = False}))) (steering stage tick)
               ]
       , testGroup "a map can be made whatever is allowed" . eachOf (Set.empty : map one (range (minBound, maxBound))) $ \allowed ->
           length (catMaybes (sectionsOf defaultRecipe{sections = 8, easiest = 10, allowed} [])) @?= 8
       , testGroup "the ways only need what is allowed" . eachOf [(Slingshot, "SJ"), (SuperJump, "sling"), (CancelGa, "sling")] $ \(tech, other) ->
           [ describe s.route.way
           | Just (_, s) <- sectionsOf defaultRecipe{sections = 3, allowed = one tech} []
           , any (`T.isInfixOf` describe s.route.way) [other, "crouch", "bhop"]
           ]
             @?= []
       ]
  where
    -- The ticks at which the launch of a section's way works.
    launches level n stage = [tick | (tick, p) <- pulledBy level n stage, isJust (arrives (flownOn level stage.route.way p))]
    pulledBy level n stage = zip [1 :: Int ..] (gaFrom level (standingAt level n) stage.route.way.start)
    steering stage tick = take 40 [(atan2 (-to.x) (-to.z) + turn, 1 + floor (60 * forward), floor (200 * end)) | (turn, forward, end) <- zip3 (numbers (-0.5, 0.5) 1) (numbers (0, 1 :: Double) 2) (numbers (0, 1 :: Double) 3)]
      where
        to = stage.to.cpCentre - stage.from.cpCentre
        numbers limits n = randomRs limits (mkStdGen (3 * tick + n))

-- | So many sections from one difficulty to another, each in a level that ends with it, but only with its own
-- checkpoints.
sectionsFrom :: Int -> Double -> Double -> [(Level, Procedural.Stage)]
sectionsFrom sections easiest hardest = sectionsMade defaultRecipe{sections, easiest, hardest}

sectionsMade :: Recipe -> [(Level, Procedural.Stage)]
sectionsMade recipe =
  [ (level{crystals = [crystalOf 0 stage.crystal], checkpoints = [stage.from, stage.to], orbs = map ($ 0) stage.orbs}, stage)
  | m <- buildMap recipe []
  , m.steps == 0
  , let level = m.soFar
  , stage : _ <- [m.made]
  ]

-- | Hard sections in which the player jumps for an orb before GA, of the first map that has some.
regaining :: [(Level, Procedural.Stage)]
regaining = concat (take 1 (filter (not . null) [filter (\(_, s) -> s.trick.opening == Regained) (sectionsMade defaultRecipe{sections = 12, easiest = 14, hardest = 14, mapNumber}) | mapNumber <- [1 .. 8]]))

wayTests :: [TestTree]
wayTests =
  [ testCase "there are several ways over open ground, the fastest first" $ do
      let times = map (.seconds) (found [] (V3 0 0 (-25)))
      assertBool "several" (length times > 3)
      assertBool "in order" (and (zipWith (<=) times (drop 1 times)))
  , testCase "a tall tower takes a superjump" $ filter (not . T.isInfixOf "SJ") (map (describe . (.way)) (found [tower 16] (V3 0 16 (-22)))) @?= []
  , testCase "none is too far" $ map (describe . (.way)) (found [] (V3 0 0 (-200))) @?= []
  , testCase "none goes through a wall" $ map (describe . (.way)) (found [box (V3 0 20 (-19)) (V3 100 20 1)] (V3 0 0 (-25))) @?= []
  ]
  where
    found solids to = lastOr [] (waysThrough (scene (map (Ground,) solids <> [ground]) [V3 0 5 (-14)] [0, to]){checkpoints = map (circle 2.5 (Uses 1)) [0, to]} 0)
    tower high = box (V3 0 (high / 2) (-22)) (V3 3 (high / 2) 3)

-- | Tries at the ways of hard sections, each with one thing off.
feedbackTests :: [TestTree]
feedbackTests =
  [ testCase name $ do
      let told = [(describe w, was, said w) | (level, w) <- sections, needs w, Just was <- [failure level w (change w)]]
      assertBool "some fail" (not (null told))
      [t | t@(_, was, wanted) <- told, was /= Just wanted] @?= []
  | (name, needs, change, said) <-
      [ ("an early launch", const True, \w -> fromLaunch w (later (-26)), (<> " 18 ms early") . launchName)
      , ("a late launch", const True, \w -> fromLaunch w (later 26), (<> " 18 ms late") . launchName)
      , ("a late launch with a toggled GA", const True, \w es -> sortOn (.evTime) (at (launchTime w + 26 + 1.5 * tickMs) LetGoGa : fromLaunch w (later 26) es), (<> " 18 ms late") . launchName)
      , ("no launch", const True, \w -> filter ((< launchTime w) . (.evTime)), ("No " <>) . techOf)
      , ("another launch", isSj, \w -> fromLaunch w (\e -> if e.evKind == Press Crouch then e{evKind = Press Jump} else e), const "Sling instead of SJ")
      , ("no forward", isSj, const (filter ((/= Press Forward) . (.evKind))), const "No forward")
      , ("aimed to the left", const True, \w -> fromLaunch w (\e -> e{evYaw = e.evYaw + 0.6}), const "Aimed 34.4° too far left")
      , ("no crouch", \w -> w.start == crouchGa, \w -> filter (\e -> e.evTime > launchTime w || e.evKind == Press GA), const "No crouch before GA")
      ]
  ]
    ++ [testCase "nothing is off" $ [describe w | (level, w) <- sections <> map (fmap (.route.way)) regaining, isJust (failure level w id)] @?= []]
  where
    sections = [(level, s.route.way) | (level, s) <- sectionsFrom 8 17 20 <> sectionsMade defaultRecipe{sections = 2, easiest = 17, hardest = 17, allowed = one SuperJump}, s.route.way.start `elem` [Mparkour.Ways.plain, crouchGa]]
    isSj w = techOf w == "SJ"
    launchName = capital . techOf
    launchTime w = fromIntegral (begins w.start + w.after) * tickMs
    later by e = e{evTime = e.evTime + by}
    fromLaunch w f = map (\e -> if e.evTime > launchTime w then f e else e)
    -- What is said about a try, if it doesn't get there.
    failure level w change = go 0 (standingAt level 0) noTry (change (keysFor level w))
      where
        go tick p try events
          | next.checkpoint > 0 = Nothing
          | tick > ticksIn 16 || next.deaths > 0 = Just (mistake level 0 w tick now')
          | otherwise = go (tick + 1) next now' rest
          where
            (now, rest) = span ((< fromIntegral (tick + 1) * tickMs) . (.evTime)) events
            next = tickPlayer level now p
            now' = watch tick now p next try
    -- The keys of a way, in the middle of their ticks.
    keysFor level w = gaKeys level (standingAt level 0) w.start <> keysAt w.heading (pitchOf w.move) [(begins w.start + w.after + k, kind) | (k, kind) <- keysOf w, k < ticksIn 16]

-- | A run of 300 ticks, first heard at some tick and then in parts of so many ticks.
ghostFollows :: Level -> Assertion
ghostFollows course = do
  forM_ [(start, size) | start <- [0, 6, 120], size <- [6, 60]] $ \(start, size) -> do
    -- Once it plays, it doesn't believe a state.
    let messages = [(n, if n == start then Just (stateAt n) else newPlayer course <$ guard (n > start + size)) | n <- [start, start + size .. 300]]
        heard = drop 1 (scanl (\g (n, latest) -> play =<< hears latest [n - size + 1 .. n] g) Nothing messages)
    map (fmap (.body.now)) heard @?= [Just (stateAt n) | (n, _) <- messages]
  -- Before that, it goes on from the latest.
  ((.body.now) <$> hears (Just (stateAt 200)) [101 .. 200] (hears (Just (stateAt 100)) [] Nothing)) @?= Just (stateAt 200)
  where
    (whole, _) = runOf course 300
    stateAt = snd . runOf course
    -- Sent as text, with the inputs of these ticks.
    hears latest ticks = hear "" (readText . show . (whole.start,[] :: [Int],) =<< latest) (Seq.fromList (mapMaybe (\t -> Seq.lookup (t - 1) whole.inputs) ticks))
    play g = find (\g' -> g'.body.played == length g.heard.inputs) (iterate (follow 16 (Just course)) g)

-- | It is where the run was after as many ticks, also when the timer goes back.
ghostRaces :: Level -> Assertion
ghostRaces course = zipWithM_ (@?=) (mapMaybe (fmap (.body.now)) (drop 1 (scanl (\g time -> race time course <$> g) ghost times))) [snd (runOf course (ceiling time)) | time <- times]
  where
    (whole, _) = runOf course 300
    ghost = Just (ghostOf "" (standing course whole.start) whole)
    times = [0, 0.4 .. 100] <> [0.7, 1.2 .. 50]

-- | A run of so many ticks and where it ends.
runOf :: Level -> Int -> (Log, PlayerState)
runOf course ticks = foldl' (\now _ -> tick now) (Log start mempty, standing course start) [1 .. ticks]
  where
    start = Start{number = 1, origin = FromFile "", yaw = 0.3, pitch = 0, held = Set.fromList [Forward]}
    tick (l, p) = (record now l, tickPlayer course now p)
      where
        now = [e | e <- concatMap snd (take 1 sectionRuns), floor (e.evTime / tickMs) == length l.inputs]
