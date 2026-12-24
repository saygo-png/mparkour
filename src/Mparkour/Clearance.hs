{-@ LIQUID "--reflection" @-}

-- | The heart of the passability checker ("Mparkour.Reach"): does a flight pass a block
-- without touching it? test/proofs/ClearanceProofs.hs proves the answer right.
module Mparkour.Clearance (Leg (..), Block (..), Side (..), height, within, clear) where

-- | A part of a flight that only goes up or only goes down: its height at the start, its
-- upward speed there, the gravity, and how many seconds it lasts.
data Leg = Leg {start :: Double, climb :: Double, pull :: Double, lasts :: Double}

{-@ data Leg = Leg
      { start :: Double
      , climb :: Double
      , pull :: {v:Double | v >= 0}
      , lasts :: {v:Double | v >= 0 && (climb <= 0 || pull * v <= climb)}
      } @-}

-- | A block between two heights.
data Block = Block {bottom :: Double, top :: Double}

-- | An upright side of a block: what flies by is inside of it while @slope * time <= room@.
data Side = Side {slope :: Double, room :: Double}

{-@ reflect height @-}

-- | The height of a leg after some seconds.
height :: Leg -> Double -> Double
height l t = start l + climb l * t - 0.5 * (pull l * t * t)

{-@ reflect within @-}

-- | Whether a time is inside of all the sides.
within :: [Side] -> Double -> Bool
within [] _ = True
within (s : ss) t = slope s * t <= room s && within ss t

{-@ reflect clear @-}

-- | Whether a leg misses a block between two times. The sides narrow those down to when
-- the leg is inside of them all. Then it has to be above or below, at both ends.
clear :: Leg -> Block -> [Side] -> Double -> Double -> Bool
clear l b [] from to =
  from > to || (height l from >= top b && height l to >= top b) || (height l from <= bottom b && height l to <= bottom b)
clear l b (s : ss) from to
  | slope s > 0, room s / slope s < to = clear l b ss from (room s / slope s)
  | slope s < 0, room s / slope s > from = clear l b ss (room s / slope s) to
  | slope s == 0, room s < 0 = True
  | otherwise = clear l b ss from to
