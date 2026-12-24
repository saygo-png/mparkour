{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StrictData #-}

-- | Plays recorded inputs in the game's sim, in a copy of the Workshop scene, and compares
-- the flight with Overwatch's (calibration/README.md).
module Main (main) where

import Data.Bits (testBit)
import Data.List (group, isPrefixOf, sort, sortOn)
import Data.Maybe (fromJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Sim
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)

-- | What Overwatch logged at one moment, with positions relative to the start.
data Sample = Sample
  { time :: Double
  -- ^ Milliseconds on Overwatch's clock.
  , state :: Int
  -- ^ The bits of @state()@ in workshop.opy.
  , at :: Vec
  , speed :: Vec
  , look :: Vec
  }

-- | Everything between two presses of Interact.
data Recording = Recording
  { bot :: Vec
  , samples :: [Sample]
  }

-- | A key going down or up.
data Key = Key
  { keyTime :: Double
  , action :: Action
  , down :: Bool
  }

main :: IO ()
main =
  getArgs >>= \case
    [inputs, workshop] -> do
      recordings <- filter (not . null . (.samples)) . parseWorkshop <$> readFile workshop
      keys <- parseInputs <$> readFile inputs
      let seen = concatMap (keysIn . (.samples)) recordings
      case clockOffset (map snd seen) keys of
        Nothing -> die "The two files have no key presses in common."
        Just (offset, matched, total) -> do
          printf "clocks: %d of %d key changes in Overwatch's log line up\n" matched total
          let onGameClock = sortOn (.keyTime) [atTick seen k{keyTime = k.keyTime + offset} | k <- keys]
              flights = [(f, compareFlight r.bot onGameClock f) | r <- recordings, f <- stretches r.samples]
          mapM_ putStrLn (zipWith (uncurry . summary) [1 ..] flights)
          writeFile "replay.csv" . unlines $ csvHeader : concat (zipWith csvRows [1 ..] (map snd flights))
    _ -> die "usage: Replay INPUTS WORKSHOP-LOG"

-- * Reading the files

-- | Overwatch masks digits it takes for a slur with asterisks; those lines are skipped.
parseWorkshop :: String -> [Recording]
parseWorkshop = foldr add [] . mapMaybe entry . filter ('*' `notElem`) . lines
  where
    entry line = case words (drop 1 (dropWhile (/= ']') line)) of
      "scene" : rest | [_, x, y, z, bx, by, bz] <- numbers rest -> Just (Left (fromOverwatch x y z, fromOverwatch bx by bz))
      "s" : rest | [t, s, _, x, y, z, vx, vy, vz, lx, ly, lz] <- numbers rest -> Just (Right (Sample t (round s) (fromOverwatch x y z) (fromOverwatch vx vy vz) (normalize (fromOverwatch lx ly lz))))
      _ -> Nothing
    numbers = map read . words . map (\c -> if c `elem` "(),|" then ' ' else c) . unwords
    -- Samples gather in front, until the line that starts their recording.
    add (Right s) (Recording{bot = 0, samples = ss} : rest) = Recording 0 (s : ss) : rest
    add (Right s) rest = Recording 0 [s] : rest
    add (Left (start, target)) (Recording{bot = 0, samples = ss} : rest) =
      Recording (target - start) [s{at = s.at - start} | s <- ss] : rest
    add (Left _) rest = rest

-- | Overwatch's x points left when z points ahead; ours points right when -z does. Both have y up.
-- The log has everything times 100.
fromOverwatch :: Double -> Double -> Double -> Vec
fromOverwatch x y z = 0.01 *^ V3 (-x) y (-z)

-- | An action is down while any of its keys is.
parseInputs :: String -> [Key]
parseInputs = merge Set.empty . sortOn (\(t, _, _, _) -> t) . concatMap (key . words) . filter (not . ("#" `isPrefixOf`)) . lines
  where
    key (t : name : what : _)
      | Just a <- lookup name bindings = case what of
          "press" -> [(read t, name, a, True)]
          "release" -> [(read t, name, a, False)]
          -- A turn of the wheel holds its action for one Overwatch tick.
          _ -> [(read t, name, a, True), (read t + sampleTime, name, a, False)]
    key _ = []
    merge _ [] = []
    merge held ((t, name, a, isDown) : rest)
      | isHeld held' == isHeld held = merge held' rest
      | otherwise = Key t a isDown : merge held' rest
      where
        held' = (if isDown then Set.insert else Set.delete) (a, name) held
        isHeld = any ((== a) . fst)

-- | saygo's keys for Mercy.
bindings :: [(String, Action)]
bindings =
  [ ("W", Forward)
  , ("A", StrafeLeft)
  , ("S", Back)
  , ("D", StrafeRight)
  , ("Space", Jump)
  , ("WheelDown", Jump)
  , ("LCtrl", Crouch)
  , ("LeftBracket", Crouch)
  , ("LShift", GA)
  , ("MouseLeft", Beam)
  ]

-- | What is held in a sample.
heldIn :: Sample -> Set.Set Action
heldIn s = Set.fromList [a | (bit, a) <- zip [0 ..] [Forward, StrafeLeft, Back, StrafeRight, Jump, Crouch, GA, Beam], testBit s.state bit]

onGround, inGa, crouching :: Sample -> Bool
onGround s = testBit s.state 8
inGa s = testBit s.state 9
crouching s = testBit s.state 10

-- * Lining up the clocks

-- | The key changes that Overwatch saw, with the first sample that shows them.
keysIn :: [Sample] -> [(Sample, Key)]
keysIn ss =
  [ (b, Key b.time a isDown)
  | (a', b) <- zip ss (drop 1 ss)
  , (isDown, as) <- [(True, heldIn b Set.\\ heldIn a'), (False, heldIn a' Set.\\ heldIn b)]
  , a <- Set.toList as
  ]

-- | Milliseconds between two samples. Overwatch shows a key change up to this late.
sampleTime :: Double
sampleTime = 16

-- | Moves a key to the tick that Overwatch reacted to it in. The first sample that shows a key
-- already has its effect on walking and jumping. GA, its launches and a crouch before it follow
-- one sample later.
atTick :: [(Sample, Key)] -> Key -> Key
atTick seen k = case sortOn (away . snd) [s | s <- seen, (snd s).action == k.action, (snd s).down == k.down] of
  s@(sample, _) : _ | away (snd s) < 2 * sampleTime -> k{keyTime = sample.time - (if k.action `elem` [GA, Crouch] || k.down && inGa sample then 0 else sampleTime)}
  _ -> k
  where
    away s = abs (s.keyTime - k.keyTime)

-- | What to add to the recorder's times to get Overwatch's, how many of Overwatch's key changes
-- then have a recorded one, and how many there are. It is the difference that most pairs of
-- the same key change share.
clockOffset :: [Key] -> [Key] -> Maybe (Double, Int, Int)
clockOffset seen keys = case sortOn (Down . length) (group (sort (map bin differences))) of
  (best : _) : _ -> Just (median (near best) - sampleTime / 2, length (near best), length seen)
  _ -> Nothing
  where
    differences = [s.keyTime - k.keyTime | s <- seen, k <- keys, s.action == k.action, s.down == k.down]
    bin d = round (d / 20) :: Int
    near best = [d | d <- differences, abs (d - 20 * fromIntegral best) < 40]
    median xs = sort xs !! (length xs `div` 2)

-- * Comparing

-- | The flights: each from standing still to standing still, with up to 20 samples on the
-- ground before it, because a crouch can come first.
stretches :: [Sample] -> [[Sample]]
stretches = go []
  where
    go before ss = case span still (dropWhile (not . still) ss) of
      (resting, more@(_ : _)) -> (runUp (reverse resting <> before) <> moving <> take 1 after) : go (reverse moving) after
        where
          (moving, after) = break still more
      _ -> []
    runUp = reverse . take 20 . takeWhile (\s -> onGround s && not (inGa s))

still :: Sample -> Bool
still s = onGround s && not (inGa s) && norm s.speed < 0.01

data Compared = Compared
  { sample :: Sample
  , ours :: PlayerState
  , apart :: Double
  }

-- | Our flight from where Overwatch's began, with the same inputs.
compareFlight :: Vec -> [Key] -> [Sample] -> [Compared]
compareFlight target keys ss = [Compared s p (norm (p.pos - s.at)) | (s, p) <- zip (drop 1 ss) (atTimes 0 states (drop 1 ss))]
  where
    first = head ss
    level = workshopScene target
    begin = first.time
    end = (last ss).time
    states = runLog level (standing level first) events (ceiling ((end - begin) / tickMs) + 2)
    events = sortOn (.evTime) (looks <> presses)
    -- The look of a sample already steered its tick.
    looks = [event (s.time - sampleTime) Look s.look | s <- drop 1 ss]
    presses = [event k.keyTime ((if k.down then Press else Release) k.action) (lookAt k.keyTime) | k <- keys, k.keyTime >= begin, k.keyTime < end] <> [event begin (Press Crouch) first.look | crouching first]
    event t kind dir = Event{evTime = t - begin, evYaw = atan2 (-dir.x) (-dir.z), evPitch = asin (max (-1) (min 1 dir.y)), evKind = kind}
    lookAt t = case span ((< t) . (.time)) ss of
      (before@(_ : _), b : _) -> let a = last before in normalize (a.look + ((t - a.time) / max 1 (b.time - a.time)) *^ (b.look - a.look))
      _ -> first.look
    -- The state at each sample, with its place between the two ticks around it.
    atTimes k ps (s : rest)
      | a : b : _ <- ps' = a{pos = a.pos + (ticks - fromIntegral n) *^ (b.pos - a.pos)} : atTimes n ps' rest
      where
        ticks = max 0 ((s.time - begin) / tickMs - 1)
        n = floor ticks
        ps' = drop (n - k) ps
    atTimes _ _ _ = []

-- | A player on the ground where Overwatch's is.
standing :: Level -> Sample -> PlayerState
standing level s =
  (newPlayer level)
    { pos = s.at
    , vel = s.speed
    , held = Set.delete Crouch (heldIn s)
    , grounded = True
    , bhopStored = True
    }

-- | The Workshop scene: flat ground, safe everywhere, and the bot as the crystal, whose place is
-- the middle of its body.
workshopScene :: Vec -> Level
workshopScene target =
  emptyLevel
    { solids = [Solid{material = Ground, poly = floorPoly}]
    , crystals = [Crystal{crystalPos = target + V3 0 (standHeight / 2) 0, crystalTurn = Turn 0 0}]
    , checkpoints = [Checkpoint{cpCentre = 0, cpRadius = 1000, cpGa = Unlimited, cpHint = ""}]
    }
  where
    floorPoly = fromJust (brushPoly [Plane n d | (n, d) <- [(V3 0 1 0, 0), (V3 0 (-1) 0, 1), (V3 1 0 0, 500), (V3 (-1) 0 0, 500), (V3 0 0 1, 500), (V3 0 0 (-1), 500)]])

-- * Output

summary :: Int -> [Sample] -> [Compared] -> String
summary n logged cs =
  printf "flight %3d at %8.2f s, %5.2f s: %s, worst %5.2f m, end %5.2f m  %s" n (t0 / 1000) ((t1 - t0) / 1000) apartAt (maximum (map (.apart) cs)) (last cs).apart (unwords pressed)
  where
    t0 = (head cs).sample.time
    t1 = (last cs).sample.time
    apartAt = case filter ((> 0.1) . (.apart)) cs of
      c : _ -> printf "10 cm apart after %5.2f s" ((c.sample.time - t0) / 1000) :: String
      [] -> "never 10 cm apart         "
    pressed = [show k.action | (_, k) <- keysIn logged, k.down]

csvHeader :: String
csvHeader = "flight,ms,state,ow_x,ow_y,ow_z,ow_vx,ow_vy,ow_vz,our_x,our_y,our_z,our_vx,our_vy,our_vz,apart"

csvRows :: Int -> [Compared] -> [String]
csvRows n cs =
  [ printf "%d,%.0f,%d,%s,%s,%s,%s,%.3f" n c.sample.time c.sample.state (vec c.sample.at) (vec c.sample.speed) (vec c.ours.pos) (vec c.ours.vel) c.apart
  | c <- cs
  ]
  where
    vec v = printf "%.3f,%.3f,%.3f" v.x v.y v.z :: String
