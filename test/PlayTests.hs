-- | Tests of the game around the sim ("Mparkour.Model"): keys pressed at some times, in frames of any length.
module PlayTests (playTests) where

import Data.Set qualified as Set
import Mparkour.Bindings
import Mparkour.Ghosts
import Mparkour.Level
import Mparkour.Model
import Mparkour.Options
import Mparkour.Prelude
import Mparkour.Sim
import System.Random (StdGen, mkStdGen, randomR)
import Test.Tasty
import Test.Tasty.HUnit

playTests :: Level -> [TestTree]
playTests course =
  [ testGroup "the frame rate changes nothing" [testCase name (mapM_ (sameAtAnyRate (game toggleGa)) plays) | (toggleGa, name) <- gaKeys]
  , testGroup "a run's inputs replay it" [testCase name (mapM_ (replays course . randomPlay (game toggleGa)) plays) | (toggleGa, name) <- gaKeys]
  , testCase "random plays try everything" $ do
      let ends = map (randomPlay (game False)) plays
      assertBool "launches" (or [True | m <- ends, Launch _ <- m.sounds])
      assertBool "deaths" (or [True | m <- ends, Death <- m.sounds])
      assertBool "skips" (any (isJust . (.me.now.skippedFrom)) ends)
      assertBool "restarts" (any ((> 2) . (.run.mine.start.number)) ends)
  , testCase "a jump held right after a tap jump glides" $ do
      let m = play 30 200 [(50, TapJump, True), (52, TapJump, False), (55, Act Jump, True)] (game False)
      assertBool "jump is held" (Set.member Jump m.me.now.held)
  , testCase "a launch right after letting go of GA sounds" $ do
      let m = play 60 900 [(50, Act GA, True), (600, Act GA, False), (625, Act Jump, True)] (game False)
      [() | Launch _ <- m.sounds] @?= [()]
  , testCase "a toggled GA is let go when it ends" $ do
      let flight = [(play 60 time [(50, Act GA, True), (60, Act GA, False)] (game True)).me.now | time <- [100, 125 ..]]
          ended = dropWhile (isJust . (.ga)) flight
      assertBool "it goes on without the key" (isJust (join (viaNonEmpty head (map (.ga) (drop 4 flight)))))
      -- It is let go of in the tick after.
      (Set.member GA . (.held) <$> ended !? 1) @?= Just False
  , testCase "the run after a skip back to the start has no keys from before" $
      -- A key in the same tick as the skip.
      replays course (play 60 1000 [(100, SkipForward, True), (100, SkipForward, False), (500, Act GA, True), (501, SkipBack, True)] (game False))
  , testCase "a finished run has no ways to show" $ do
      let skips = [(200 * fromIntegral i, SkipForward, True) | i <- [1 .. length course.checkpoints]]
          m = play 60 (200 * fromIntegral (length skips) + 100) skips (game False){options = (defaultOptions False){showWays = True}}
      assertBool "finished" (isJust m.me.now.finishedAt)
      assertBool "no ways" (isNothing m.guide)
  ]
  where
    plays = [1 .. 100]
    gaKeys = [(False, "held GA"), (True, "toggled GA")]
    randomPlay start n = play 60 5000 (randomKeys ([SkipForward, SkipBack, RestartRun] <> anywhere) n) start
    game toggleGa = startOver (aimed (playMap "course" (addMap map' (initialModel False (defaultOptions False){toggleGa} (mkStdGen 0) 0)))){playing = True}
    map' = GameMap{file = "course", about = course, mapLevel = course, runs = [], best = Nothing}
    -- Looks at the first crystal.
    aimed m = m{me = bodyOf (standing course (Start 1 m.course.origin (yawTo there) (asin there.y) mempty))}
    there = normalize (sum (take 1 (activeCrystals course (newPlayer course))) - eyePos (newPlayer course))

-- | When a key goes down or up, in ms.
type Key' = (Double, Command, Bool)

-- | Plays for so many ms, with so many frames per second and one more at the end.
play :: Double -> Double -> [Key'] -> Model -> Model
play fps time keys start = fst (foldl' frame (start, map raw keys) (takeWhile (< time) [0, 1000 / fps ..] <> [time]))
  where
    -- The look sways around where it was.
    lookAt at = (start.me.now.yaw + 0.3 * sin (at / 700), start.me.now.pitch)
    raw (at, command, down) = uncurry (Raw at (Commanded command down)) (lookAt at)
    frame (m, raws) t = let (now, later) = span ((<= t) . (.rawTime)) raws in (nextFrame t now (lookAt t) [] m, later)

-- | The same keys lead to the same, tick by tick.
sameAtAnyRate :: Model -> Int -> Assertion
sameAtAnyRate start n = forM_ [30, 144, 1000] $ \fps -> outcome fps @?= outcome 60
  where
    outcome fps = let m = play fps 5000 (randomKeys anywhere n) start in (m.me.now, map tickToText (toList m.run.mine.inputs))

-- | What is saved of a run, and sent to others, leads to where the player is. Only the deaths before it aren't known there.
replays :: Level -> Model -> Assertion
replays course m = ofRun (flipfoldl' (tickPlayer course) (standing course m.run.mine.start) m.run.mine.inputs) @?= ofRun m.me.now
  where
    ofRun p = (p{deaths = 0, skippedFrom = Nothing}, isJust p.skippedFrom)

-- | Everything that doesn't change the run between two ticks.
anywhere :: [Command]
anywhere = TapJump : BackToCheckpoint : map Act every <> replicate 6 (Act GA) <> replicate 4 (Act Jump) <> replicate 4 (Act Forward)

-- | Keys of these commands, each pressed and let go in turn.
randomKeys :: [Command] -> Int -> [Key']
randomKeys choices n = takeWhile (\(at, _, _) -> at < 5000) (go 0 Set.empty (mkStdGen n))
  where
    go :: Double -> Set Command -> StdGen -> [Key']
    go at down gen = (at', command, isNew) : go at' ((if isNew then Set.insert else Set.delete) command down) gen''
      where
        (gap, gen') = randomR (0, 160) gen
        (picked', gen'') = randomR (0, length choices - 1) gen'
        at' = at + gap
        command = fromMaybe TapJump (choices !? picked')
        isNew = not (Set.member command down)
