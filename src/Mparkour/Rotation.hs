{- | Rotations for placing things in the view: the camera's look rotation,
and the wand and beam that turn toward a bot. The quaternions are linear's,
whose conventions match three.js, so the results can be handed to it
directly.
-}
module Mparkour.Rotation (
  Quaternion (..),
  axisAngle,
  rotate,
  slerp,
  conjugate,
  look,
  fromUnitVectors,
) where

import Linear (Quaternion (..), axisAngle, conjugate, rotate, slerp)
import Mparkour.Geometry

{- | The camera's rotation for a yaw and pitch: yaw about the vertical, then
pitch about the camera's own x axis (three.js Euler order @YXZ@).
-}
look :: Double -> Double -> Quaternion Double
look yaw pitch = axisAngle up yaw * axisAngle (V3 1 0 0) pitch

-- | The shortest rotation taking one unit vector to another.
fromUnitVectors :: Vec -> Vec -> Quaternion Double
fromUnitVectors a b
  -- Opposite: half a turn about any axis at right angles to a.
  | r < 1e-9 = Quaternion 0 (normalize (if abs a.x > abs a.z then V3 (-a.y) a.x 0 else V3 0 (-a.z) a.y))
  | otherwise = normalize (Quaternion r (cross a b))
  where
    r = dot a b + 1
