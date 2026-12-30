-- | Reads the log of experiments.opy and plays every trial in our sim. "Experiments LOG [trial]"
-- prints how far apart each trial gets (or every sample of one); "--fake trials.txt" prints such a
-- log from our sim, to try this out.
module Main (main) where

import Data.Bits (testBit, (.&.), shiftR)
import Data.List (isPrefixOf, foldl', sortOn)
import Data.Maybe (fromJust, isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Sim
import System.Environment (getArgs)
import Text.Printf (printf)

data Sample = Sample {tick, state :: Int, at, speed :: Vec}
data Trial = Trial {name :: String, target :: Vec, took :: Double, steps :: [(Int, Int, Double)], samples :: [Sample], looks :: [(Int, Double, Double)]}

main :: IO ()
main = getArgs >>= \case
  ["flights"] -> mapM_ (putStrLn . uncurry flight) flights
  ["--fake", f] -> readFile f >>= putStr . fake . lines
  [f, names] -> run f names >>= mapM_ judge
  ["sync", f, names] -> run f names >>= mapM_ (tight False)
  ["sync", f, names, n] -> run f names >>= tight True . (!! read n)
  [f, names, n] -> run f names >>= detail . (!! read n)
  _ -> putStrLn "usage: Experiments LOG trials.txt [TRIAL] | --fake trials.txt"
  where
    run f names = do
      ns <- map (takeWhile (/= '|')) . lines <$> readFile names
      ts <- parse . filter ('*' `notElem`) . lines <$> readFile f
      pure (zipWith (\n t -> t{name = n}) ns ts)

judge :: Trial -> IO ()
judge t = printf "%-75s %s worst %6.3f at %3d, end %6.3f  %s\n" t.name (if abs (t.took - expected) < 1 then "" else printf "TOOK %.0f/%.0f" t.took expected :: String) worst w (last ds) marks
  where
    os = simulate t
    ds = [norm (s.at - (os !! s.tick).pos) | s <- t.samples]
    (worst, w) = maximum (zip ds (map (.tick) t.samples))
    ((_, _, _) : (from, to, _) : _) = t.steps
    expected = 16 * fromIntegral (to - from)
    marks = unwords [m | (m, b) <- [("GA", 9)], any (\s -> testBit s.state b) t.samples] :: String

-- | The errors of single steps between samples, each from Overwatch's own state.
tight :: Bool -> Trial -> IO ()
tight everything t = do
  printf "%s | start %s, GA %d late, sum %.3f\n" t.name (show3 off) late (score late)
  sequence_ [printf "   %3d %5d%s v %s | dv %s dp %s\n" s.tick s.state (if isJust q.ga then "g" else " " :: String) (show3 s.speed) (show3 (s.speed - q.vel)) (show3 (100 *^ (s.at - q.pos))) | (s, q) <- pairs late, everything || norm (s.speed - q.vel) > 0.04 || norm (s.at - q.pos) > 0.004]
  where
    off = offsets !! 6
    offsets = iterate (\o -> o + horizontal ((head t.samples).at - (fst (synced o 0 [] t !! (head t.samples).tick)).pos)) 0
    late = snd (minimum [(score l, l) | l <- [0 .. 6]])
    pairs l = [(s, q) | s <- drop 1 t.samples, let q = snd (sy !! s.tick)] where sy = synced off l t.samples t
    score l = sum [min 1 (norm (s.speed - q.vel)) | (s, q) <- pairs l]
    show3 v = printf "%6.3f %6.3f %7.3f" v.x v.y v.z :: String

detail :: Trial -> IO ()
detail t = do
  print t.steps
  sequence_ [printf "%3d %5d%s  at %s v %s | %s v %s | %.3f\n" s.tick s.state (if isJust o.ga then "g" else " " :: String) (v3 s.at) (v3 s.speed) (v3 o.pos) (v3 o.vel) (norm (s.at - o.pos)) | s <- t.samples, let o = os !! s.tick]
  where
    os = simulate t
    v3 v = printf "%7.3f %7.3f %8.3f" v.x v.y v.z :: String

-- | Our player as each tick's sample shows them. A step acts one tick later.
simulate :: Trial -> [PlayerState]
simulate = map fst . synced 0 0 [] . lowJumps

-- | Where a jump waits for the player to come down (JUMP_LOW), the tick at which our player does.
lowJumps :: Trial -> Trial
lowJumps t = t{steps = concatMap at t.steps}
  where
    at (n, 30, x) = take 1 [(i, 3, 0) | (i, p) <- take 600 (zip [0 ..] (simulate t{steps = [s | s@(_, c, _) <- t.steps, c /= 30]})), i > n, p.vel.y < 0, p.pos.y < x]
    at s = [s]

-- | Every tick: our player, and where they would be had they gone on from Overwatch's last sample.
-- The start is off by some way, and GA starts some ticks late.
synced :: Vec -> Int -> [Sample] -> Trial -> [(PlayerState, PlayerState)]
synced off late known t = map (\((p, _, _, _, _), q) -> (p, q)) (iterate (\(s, _) -> let r@(p, a, b, c, k) = longer (go s) in case lookup k [(x.tick, x) | x <- known] of { Just x -> ((p{pos = x.at, vel = x.speed}, a, b, c, k), p); _ -> (r, p) }) ((start, 0, aimAt start, (0, 0), 0), start))
  where
    tgt = head (head (crystalsAt t))
    -- A boost started by a forced key lasts a tick longer than one started by a real key.
    -- And its GA has charged for longer.
    charged p = p{ga = (\g -> g{gaTime = g.gaTime + 0.017}) <$> p.ga}
    longer (p, a, b, c, k) = (if p.boost == boostTime - tickDt then p{boost = boostTime - tickDt / 100} else p, a, b, c, k)
    -- Overwatch turns the player 5 ticks after setFacing, and walks that way a tick before it launches that way.
    -- Letting go of the walking keys acts a tick later too. It reacts to a forced crouch a tick later than
    -- to a forced GA, but not to one in GA.
    steps' = [(if c == 1 then n + late else if c `elem` [12, 13] then n + 5 else if c `elem` [7, 8, 11] then (if or [d `elem` [1, 3, 5] && m >= n && m <= n + 5 | (m, d, _) <- drop 2 t.steps] then n + 5 else n + 4) else if c == 10 then n + 1 else if c `elem` [5, 6] && not (pulling n) then n + 1 else n, c, x) | (n, c, x) <- concatMap taps (drop 2 t.steps), null seen || c `notElem` [7, 8, 11, 12, 13]] <> seen
    -- The looks as they were logged, a tick after they act.
    seen = concat [[(if soon n then n else n - 1, 8, y), (if soon n then n else n - 1, 7, p)] | (n, y, p) <- t.looks, n > 5]
    soon n = or [d `elem` [1, 3, 5] && m >= n - 6 && m <= n - 1 | (m, d, _) <- drop 2 t.steps]
    -- From GA until it is let go or launched out of.
    pulling n = case [d | (m, d, _) <- drop 2 t.steps, m < n, d `elem` [1, 2, 3, 5]] of { [] -> False; ds -> last ds == 1 }
    taps (n, 16, x) = [(k, if even (k `div` round x) then 3 else 4, 0) | k <- [n .. 400], k `mod` round x == 0]
    taps s = [s]
    levels = [level{crystals = [Crystal{crystalPos = c, crystalTurn = Turn 0 0} | c <- cs]} | cs <- crystalsAt t]
    level = emptyLevel{solids = [Solid{material = Ground, poly = floorPoly}], crystals = [Crystal{crystalPos = tgt, crystalTurn = Turn 0 0}], checkpoints = [Checkpoint{cpCentre = 0, cpRadius = 1000, cpGa = Unlimited, cpHint = ""}]}
    floorPoly = fromJust (brushPoly [Plane n d | (n, d) <- [(V3 0 1 0, 0), (V3 0 (-1) 0, 1), (V3 1 0 0, 500), (V3 (-1) 0 0, 500), (V3 0 0 1, 500), (V3 0 0 (-1), 500)]])
    start = (newPlayer level){pos = off, grounded = True, bhopStored = True, finishedAt = Just 0}
    go (p0, yaw0, pitch0, turning, k) = (tickPlayer (levels !! k) (look' : [e{evYaw = look'.evYaw, evPitch = look'.evPitch} | e <- evs]) (if any (\e -> e.evKind `elem` [Press Jump, Press Crouch]) evs then charged p1 else p1), yaw2, pitch2, turning', k + 1 :: Int)
      where
        (p1, yaw1, pitch1, turning', evs, walk) = foldl' act (p0, yaw0, pitch0, turning, [], Nothing) [(c, x) | (n, c, x) <- steps', n == k]
        yaw2 = yaw1 + fst turning'
        pitch2 = pitch1 + snd turning'
        look' = ev Look
        rad d = d * pi / 180
        ev = Event 0 (rad yaw2) (rad (-pitch2))
        act (p, y, q, r, es, w) (c, x) = case c of
          1 -> press GA; 2 -> rel GA; 3 -> press Jump; 4 -> rel Jump; 5 -> press Crouch; 6 -> rel Crouch
          7 -> (p, y, x, r, es, w)
          8 -> (p, x, q, r, es, w)
          9 -> (p, y, q, r, es <> map (Event 0 (rad y) (rad (-q))) (map Release walking <> map Press (keysOf x)), w)
          10 -> (p, y, q, r, es <> map (Event 0 (rad y) (rad (-q)) . Release) walking, w)
          11 -> (p, let d = tgt - p.pos in atan2 (-d.x) (-d.z) * 180 / pi, aimAt p, r, es, w)
          12 -> (p, y, q, (x, snd r), es, w)
          13 -> (p, y, q, (fst r, x), es, w)
          14 -> (p{pos = V3 0 x 0, grounded = False}, y, q, r, es, w)
          15 -> (p{cooldown = 0, boost = 0}, y, q, r, es, w)
          20 -> act (p, y, q, r, es, w) (9, 180)
          21 -> act (p, y, q, r, es, w) (10, 0)
          -- The sim has no emotes, no changes of gravity, and only the bots that are GA targets.
          _ | c >= 17 -> (p, y, q, r, es, w)
          _ -> error "step"
          where
            press a = (p, y, q, r, es <> [Event 0 (rad y) (rad (-q)) (Press a)], w)
            rel a = (p, y, q, r, es <> [Event 0 (rad y) (rad (-q)) (Release a)], w)
        walking = [Forward, Back, StrafeLeft, StrafeRight]
        -- Only the eight directions of the keys: the nearest.
        keysOf x = let a = round (x / 45) `mod` 8 :: Int in [d | (d, as) <- [(Forward, [0, 1, 7]), (StrafeLeft, [1, 2, 3]), (Back, [3, 4, 5]), (StrafeRight, [5, 6, 7])], a `elem` as]
    -- Degrees down to the target's eyes.
    aimAt p = let d = tgt - (p.pos + V3 0 (standHeight / 2) 0) in -(atan2 d.y (norm (horizontal d)) * 180 / pi)

-- | Where the targets are, each tick. A flight moves its two bots in turn.
crystalsAt :: Trial -> [[Vec]]
crystalsAt t = map (map (+ V3 0 (standHeight / 2) 0)) $ concat (zipWith (\(from, ps) (to, _) -> replicate (to - from) ps) spots (drop 1 spots)) <> repeat (snd (last spots))
  where
    spots = scanl move (0, [t.target | null moves] <> [V3 0 h (-d) | not (null moves), (h, d) <- [(fst3 (head t.steps), snd3 (head t.steps))]]) moves
    fst3 (a, _, _) = fromIntegral a
    snd3 (_, b, _) = fromIntegral b
    move (_, ps) (n, p) = (n + 4, take 2 (p : ps))
    moves = [(n, V3 (-x) y (-z)) | (n, 17, x) <- t.steps, (m, 18, y) <- t.steps, m == n, (l, 19, z) <- t.steps, l == n]

parse :: [String] -> [Trial]
parse = finish . foldl' add [] . mapMaybe (split . words . drop 1 . dropWhile (/= ']'))
  where
    split = \case { w : ws | w `elem` ["trial", "step", "look", "s"] -> Just (w, map read (words (map (\c -> if c `elem` "()," then ' ' else c) (unwords ws))) :: [Double]); _ -> Nothing }
    add ts ("trial", [_, x, y, z, ms]) = Trial "" (ow x y z) ms [] [] [] : ts
    add (t : ts) ("step", [a, b, c]) = t{steps = (round a, round b, c) : t.steps} : ts
    add (t : ts) ("look", [n, y, p]) = t{looks = (round n, y, p) : t.looks} : ts
    add (t : ts) ("s", [n, x, y, z, vx, vy, vz]) = t{samples = Sample (round n `shiftR` 12) (round n .&. 4095) (ow x y z) (ow vx vy vz) : t.samples} : ts
    add ts _ = ts
    finish ts = reverse [t{looks = reverse t.looks, samples = reverse t.samples, steps = fixed (reverse t.steps)} | t <- ts]
    fixed = id
    ow x y z = 0.01 *^ V3 (-x) y (-z)

fake :: [String] -> String
fake rows = unlines $ concat
  [ ["[00:00:02] trial " <> show n <> " " <> v (100 *^ tgt) <> " " <> show (16 * (to - from))]
      <> ["[00:00:02] step " <> tup [fromIntegral a, fromIntegral b, c] | (a, b, c) <- ss]
      <> ["[00:00:02] s " <> printf "%d.00" (4096 * i + bits p) <> v (100 *^ flipped p.pos) <> v (100 *^ flipped p.vel) | (i, p) <- zip [0 ..] (take to (simulate t)), i >= from, (i - from) `mod` max 2 (round every) == 0]
  | (n, row) <- zip [0 :: Int ..] rows
  , let ns = map read (words (drop 1 (dropWhile (/= '|') row))) :: [Double]
  , let d0 : d1 : _ = ns
  , let ss = (round d0, round d1, 0) : drop 1 (three ns)
  , let (_ : (from, to, every) : _) = ss
  , let tgt = V3 0 d0 d1
  , let t = Trial "" (flipped tgt) 0 ss [] [] ]
  where
    three (a : b : c : r) = (round a, round b, c) : three r
    three _ = [] :: [(Int, Int, Double)]
    flipped (V3 x y z) = V3 (-x) y (-z)
    v (V3 x y z) = tup [x, y, z]
    tup [a, b, c] = printf "(%.2f, %.2f, %.2f)" (a :: Double) (b :: Double) (c :: Double)
    tup _ = ""
    bits p = sum [2 ^ b | (b, on) <- [(0 :: Int, Set.member Forward p.held), (4, Set.member Jump p.held), (5, Set.member Crouch p.held), (6, Set.member GA p.held), (8, p.grounded), (9, isJust p.ga)], on] :: Int

-- * Long flights

-- | A flight being planned: its steps so far, the current tick and look direction (degrees left).
data Plan = Plan {done :: [(Int, Int, Double)], now :: Int, facing :: Double}
type Move = Plan -> Plan

-- | A flight as a line of trials.txt. The looks are planned with our sim, so that in Overwatch they are off
-- by as much as the flight is.
flight :: String -> [Move] -> String
flight label moves = label <> "|" <> unwords [printf "%d %d %s" a b (short c) | (a, b, c) <- (8, 70, 0) : (4, p.now, 2) : reverse' p.done]
  where
    p = foldl' (flip ($)) (Plan [] 5 0) moves
    reverse' = sortOn (\(a, _, _) -> a) . reverse
    short c = let s = printf "%.2f" c :: String in if c == fromIntegral (round c :: Int) then show (round c :: Int) else s

planned :: Plan -> [PlayerState]
planned p = simulate (Trial "" 0 0 ((8, 70, 0) : (4, 0, 2) : sortOn (\(a, _, _) -> a) (reverse p.done)) [] [])

wait :: Int -> Move
wait n p = p{now = p.now + n}

does :: Int -> Double -> Move
does c x p = p{done = (p.now, c, x) : p.done}

-- | So many degrees to the left of before, and so many down.
face :: Double -> Double -> Move
face dyaw pitch p = p{done = (p.now, 7, pitch) : (p.now, 8, wrapped) : p.done, facing = wrapped}
  where wrapped = let y = p.facing + dyaw in y - 360 * fromIntegral (round (y / 360) :: Int)

-- | Waits until the player is so.
till :: (PlayerState -> Bool) -> Move
till good p = p{now = head [i | (i, s) <- drop p.now (zip [0 ..] (planned p)), good s]}

-- | GA to a target so far away, so high, and so many degrees to the left of the look direction, once GA is ready.
to' :: Double -> Double -> Double -> Move
to' d h dyaw = gaDown . aimed d h dyaw . till (\s -> s.cooldown <= 0 && isNothing s.ga)

-- | Puts a target there and looks at it.
aimed :: Double -> Double -> Double -> Move
aimed d h dyaw p = turned{done = [(max 1 (p.now - 35), c, x) | (c, x) <- [(19, -spot.z), (18, spot.y), (17, -spot.x)]] <> turned.done}
  where
    toward v = wait 8 . face dyaw v
    eyes = (planned (toward 0 p) !! (p.now + 8)).pos
    yaw = (toward 0 p).facing * pi / 180
    spot = horizontal (eyes + d *^ V3 (-sin yaw) 0 (-cos yaw)) + V3 0 h 0
    turned = toward (-(atan2 (spot.y - eyes.y) d * 180 / pi)) p

gaDown, gaUp, jump, jumpUp, crouch, crouchUp, stand, landed :: Move
gaDown = does 1 0
gaUp = does 2 0
jump = does 3 0
jumpUp = does 4 0
crouch = does 5 0
crouchUp = does 6 0
stand = does 10 0
landed = till (.grounded)

walk :: Double -> Move
walk = does 9

-- | Keeps turning left by so many degrees per tick, for so many ticks.
turning :: Double -> Int -> Move
turning r n p = does 12 0 (wait n (does 12 r p)){facing = p.facing + r * fromIntegral n}

-- | Jump held for so many ticks, then let go.
tap :: Int -> Move
tap n = jumpUp . wait n . jump

flights :: [(String, [Move])]
flights = [("flight A", flightA), ("flight B", flightB), ("flight C", flightC)]

flightA, flightB, flightC :: [Move]
flightA =
  [ walk 0, wait 25, tap 12
  , -- Full charge, a little down, GA held, two taps.
    to' 26 6 0, wait 56, face 0 8, wait 10, tap 8, wait 8, tap 8, wait 40, gaUp
  , -- Half charge and up, GA let go, turning with W and A.
    jump, to' 24 10 50, jumpUp, wait 24, face 0 (-10), wait 8, tap 1, wait 2, gaUp, wait 4, walk 45, turning 1 40, walk 0
  , -- A superjump, then GA down to a low target, and a jump out of the ground just after it ends.
    wait 6, jump, to' 20 4 (-70), jumpUp, wait 50, crouch, wait 3, crouchUp, wait 62, gaUp
  , to' 20 1.2 80, wait 50, face 0 (-15), wait 16, tap 8, wait 1, gaUp
  , -- Falls steeply out of the next one, bhops, then lands and runs on.
    wait 30, jump, to' 22 9 (-60), jumpUp, wait 30, face 0 35, wait 8, tap 1, gaUp, wait 5, jump, till ((< 0.3) . (.y) . (.pos)), wait 12, jumpUp, landed, wait 30, walk 90, wait 25, stand, wait 20, walk 0
  , -- A crouch GA from the ground, let go halfway.
    aimed 24 4 60, crouch, wait 3, gaDown, wait 30, gaUp, crouchUp, wait 20, walk 180, wait 30, walk 0
  , jump, to' 18 7 70, jumpUp, wait 60, face 180 0, wait 8, tap 1, gaUp, wait 90
  ]
flightB =
  [ -- Up from the ground, launched backwards just after it arrives.
    walk 0, wait 45, to' 20 14 0, wait 90, face 150 5, wait 10, tap 1, wait 10, tap 8, wait 10, tap 8, wait 10, tap 8
  , -- GA is still held, so the next one starts by itself.
    till ((<= 0) . (.boost)), wait 40, jump, aimed 22 6 (-40), wait 60, till (isJust . (.ga)), jumpUp, wait 40, face 0 15, wait 8, tap 8, wait 5, walk (-45), turning (-0.5) 50, gaUp, walk 0
  , -- A superjump high up, and GA in a fast fall.
    jump, to' 16 5 30, jumpUp, wait 45, crouch, wait 3, crouchUp, gaUp, till ((< 0) . (.y) . (.vel)), wait 30, to' 24 3 90, wait 40, face 0 0, wait 8, tap 1, gaUp
  , wait 20, jump, wait 60, jumpUp, landed, wait 20, tap 5, landed, wait 10
  , -- A crouch GA to arrive on, one after standing up, and a short one.
    aimed 20 1 (-90), crouch, wait 2, gaDown, wait 50, gaUp, crouchUp, wait 40, landed, wait 10
  , crouch, till ((<= 0) . (.cooldown)), wait 30, aimed 18 5 60, crouchUp, wait 3, gaDown, wait 60, face 0 (-30), wait 8, tap 10, wait 50, gaUp
  , jump, to' 9 3 120, jumpUp, wait 40, gaUp, wait 80
  ]
-- | Fully charged slingshots past the target, one after the other.
flightC =
  [ walk 0, wait 30, tap 12, sling 24 7 0 10 [8, 8] True, sling 26 9 40 5 [8, 8, 6, 10] True, walk 45, sling 22 8 60 15 [5, 5, 5] True
  , walk 0, sling 26 10 70 0 [8, 8] False, sling 25 6 60 20 [] True, walk (-45), sling 24 11 55 (-5) [4, 8, 4, 8] True, walk 0, sling 27 8 80 12 [6, 6, 12] True
  ]
  where
    -- A GA at full charge, launched so far down, with jump tapped for so many ticks (as many between), and GA held or not.
    sling d h dyaw down taps held =
      foldr (flip (.)) id ([to' d h dyaw, jumpUp, wait (round (d * 2.2)), face 0 down, wait 16, tap 1, if held then id else wait 1 . gaUp', wait 9] <> concat [[tap n, wait n] | n <- taps] <> [till ((<= 0) . (.boost)), gaUp, jump])
    gaUp' = gaUp . wait 1
