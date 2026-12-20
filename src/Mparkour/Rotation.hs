{- | Rotations as unit quaternions, for placing things in the view: the
camera's look rotation, and the wand and beam that turn toward a bot. The
conventions match three.js (@Quaternion@, and Euler order @YXZ@ for the
camera), so the results can be handed to it directly.
-}
module Mparkour.Rotation (
  Quat (..),
  identity,
  (<.>),
  conjugate,
  axisAngle,
  look,
  rotate,
  fromUnitVectors,
  slerp,
) where

import Mparkour.Geometry

-- | A unit quaternion: vector part and scalar part.
data Quat = Quat {qx :: Double, qy :: Double, qz :: Double, qw :: Double}
  deriving stock (Eq, Show)

identity :: Quat
identity = Quat 0 0 0 1

-- | Composition: @a \<.\> b@ rotates by @b@, then by @a@.
(<.>) :: Quat -> Quat -> Quat
Quat ax ay az aw <.> Quat bx by bz bw =
  Quat
    (aw * bx + ax * bw + ay * bz - az * by)
    (aw * by - ax * bz + ay * bw + az * bx)
    (aw * bz + ax * by - ay * bx + az * bw)
    (aw * bw - ax * bx - ay * by - az * bz)

infixr 7 <.>

-- | The opposite rotation.
conjugate :: Quat -> Quat
conjugate (Quat x y z w) = Quat (-x) (-y) (-z) w

-- | A rotation by an angle (radians) about a unit axis.
axisAngle :: V3 -> Double -> Quat
axisAngle (Vector3 x y z) a = Quat (x * s) (y * s) (z * s) (cos (a / 2))
  where
    s = sin (a / 2)

{- | The camera's rotation for a yaw and pitch: yaw about the vertical, then
pitch about the camera's own x axis (three.js Euler order @YXZ@).
-}
look :: Double -> Double -> Quat
look yaw pitch = axisAngle up yaw <.> axisAngle (v3 1 0 0) pitch

rotate :: Quat -> V3 -> V3
rotate (Quat x y z w) v = v + w *| t + vcross u t
  where
    u = Vector3 x y z
    t = 2 *| vcross u v

-- | The shortest rotation taking one unit vector to another.
fromUnitVectors :: V3 -> V3 -> Quat
fromUnitVectors a b
  | r < 1e-9 =
      -- Opposite: half a turn about any axis at right angles to a.
      let Vector3 ax ay az = a
       in normalise (if abs ax > abs az then Quat (-ay) ax 0 0 else Quat 0 (-az) ay 0)
  | otherwise = let Vector3 cx cy cz = vcross a b in normalise (Quat cx cy cz r)
  where
    r = vdot a b + 1

normalise :: Quat -> Quat
normalise (Quat x y z w) = Quat (x / n) (y / n) (z / n) (w / n)
  where
    n = sqrt (x * x + y * y + z * z + w * w)

-- | Spherical interpolation, the short way round: @t = 0@ is the first, 1 the second.
slerp :: Quat -> Quat -> Double -> Quat
slerp a@(Quat ax ay az aw) (Quat bx0 by0 bz0 bw0) t
  | cosHalf >= 1 = a
  | sinSq <= 1e-12 = normalise (mix (1 - t) t)
  | otherwise =
      let sinHalf = sqrt sinSq
          half = atan2 sinHalf cosHalf
       in mix (sin ((1 - t) * half) / sinHalf) (sin (t * half) / sinHalf)
  where
    d = ax * bx0 + ay * by0 + az * bz0 + aw * bw0
    -- q and -q are the same rotation: take the one nearer a.
    (Quat bx by bz bw, cosHalf) = if d < 0 then (Quat (-bx0) (-by0) (-bz0) (-bw0), -d) else (Quat bx0 by0 bz0 bw0, d)
    sinSq = 1 - cosHalf * cosHalf
    mix ka kb = Quat (ka * ax + kb * bx) (ka * ay + kb * by) (ka * az + kb * bz) (ka * aw + kb * bw)
