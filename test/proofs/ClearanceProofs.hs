{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple" @-}

-- | Liquid Haskell's proof that 'clear' is right. Compiling this with its plugin checks it
-- (`nix build .#checks.x86_64-linux.proofs`); nothing here runs. The numbers are real
-- numbers here: rounding is not covered.
module ClearanceProofs where

import Mparkour.Clearance

{-@ sound :: l:Leg -> b:Block -> ss:[Side] -> from:{Double | 0 <= from} -> to:{Double | to <= lasts l}
      -> t:{Double | from <= t && t <= to && within ss t && clear l b ss from to}
      -> {height l t <= bottom b || top b <= height l t} @-}

-- | When 'clear' says yes, the leg is below or above the block at every moment that it is
-- inside of the sides, for every leg and block there can be.
sound :: Leg -> Block -> [Side] -> Double -> Double -> Double -> ()
sound l _ [] from to t = between l from t to
sound l b (s : ss) from to t
  | slope s > 0, room s / slope s < to = before (slope s) (room s) t `seq` sound l b ss from (room s / slope s) t
  | slope s < 0, room s / slope s > from = after (slope s) (room s) t `seq` sound l b ss (room s / slope s) to t
  | slope s == 0, room s < 0 = ()
  | otherwise = sound l b ss from to t

{-@ before :: a:{Double | a > 0} -> b:Double -> t:{Double | a * t <= b} -> {t <= b / a} @-}
before :: Double -> Double -> Double -> ()
before _ _ _ = ()

{-@ after :: a:{Double | a < 0} -> b:Double -> t:{Double | a * t <= b} -> {b / a <= t} @-}
after :: Double -> Double -> Double -> ()
after _ _ _ = ()

{-@ between :: l:Leg -> r:{Double | 0 <= r} -> t:{Double | r <= t} -> u:{Double | t <= u && u <= lasts l}
      -> {(height l r <= height l t && height l t <= height l u) || (height l u <= height l t && height l t <= height l r)} @-}

-- | A leg's height at a time is between the heights before and after.
between :: Leg -> Double -> Double -> Double -> ()
between l r t u = oneWay l r t `seq` oneWay l t u

{-@ oneWay :: l:Leg -> r:{Double | 0 <= r} -> t:{Double | r <= t && t <= lasts l}
      -> {if climb l <= 0 then height l t <= height l r else height l r <= height l t} @-}
oneWay :: Leg -> Double -> Double -> ()
oneWay l r t
  | climb l <= 0 = times (t - r) (negate (climb l)) `seq` times (pull l) ((t - r) * (t + r))
  | otherwise = times (pull l) (lasts l - t) `seq` times (pull l) (t - r) `seq` times (t - r) (climb l - pull l * t) `seq` times (t - r) (pull l * (t - r))

{-@ times :: a:{Double | 0 <= a} -> b:{Double | 0 <= b} -> {0 <= a * b} @-}
times :: Double -> Double -> ()
times _ _ = ()
