-- | Vectors and unit quaternions (three.js conventions).
module Mparkour.Math where

import GHC.Records (HasField (..))

lerp :: Double -> Double -> Double -> Double
lerp a b t = a + (b - a) * t

clampTo :: Double -> Double -> Double
clampTo m = max (-m) . min m

clamp01 :: Double -> Double
clamp01 = max 0 . min 1

-- | A point or vector in metres; y is up. Arithmetic works per axis. Its numbers are
-- stored right in it, so there is only one object in memory for each vector.
data Vec = V3 Double Double Double
  deriving stock (Eq, Ord, Show, Read)

instance Num Vec where
  V3 a b c + V3 x y z = V3 (a + x) (b + y) (c + z)
  V3 a b c - V3 x y z = V3 (a - x) (b - y) (c - z)
  V3 a b c * V3 x y z = V3 (a * x) (b * y) (c * z)
  negate (V3 x y z) = V3 (negate x) (negate y) (negate z)
  abs (V3 x y z) = V3 (abs x) (abs y) (abs z)
  signum (V3 x y z) = V3 (signum x) (signum y) (signum z)
  fromInteger n = let k = fromInteger n in V3 k k k

instance HasField "x" Vec Double where getField (V3 x _ _) = x

instance HasField "y" Vec Double where getField (V3 _ y _) = y

instance HasField "z" Vec Double where getField (V3 _ _ z) = z

up :: Vec
up = V3 0 1 0

withY :: Double -> Vec -> Vec
withY y (V3 x _ z) = V3 x y z

horizontal :: Vec -> Vec
horizontal (V3 x _ z) = V3 x 0 z

-- | The smaller and the larger number on each axis.
vmin, vmax :: Vec -> Vec -> Vec
vmin (V3 a b c) (V3 x y z) = V3 (min a x) (min b y) (min c z)
vmax (V3 a b c) (V3 x y z) = V3 (max a x) (max b y) (max c z)

-- | The corners of the box around some points.
boxOf :: [Vec] -> (Vec, Vec)
boxOf points = (foldl' vmin infinite points, foldl' vmax (-infinite) points)
  where
    infinite = V3 (1 / 0) (1 / 0) (1 / 0)

dot :: Vec -> Vec -> Double
dot (V3 a b c) (V3 x y z) = a * x + b * y + c * z

cross :: Vec -> Vec -> Vec
cross (V3 ax ay az) (V3 bx by bz) = V3 (ay * bz - az * by) (az * bx - ax * bz) (ax * by - ay * bx)

norm :: Vec -> Double
norm v = sqrt (dot v v)

normalize :: Vec -> Vec
normalize v = v ^/ norm v

-- | Normalises, or gives the fallback for a (near) zero vector.
normOr :: Vec -> Vec -> Vec
normOr fallback v
  | m < 1e-9 = fallback
  | otherwise = v ^/ m
  where
    m = norm v

infixl 7 *^, ^/

(*^) :: Double -> Vec -> Vec
k *^ V3 x y z = V3 (k * x) (k * y) (k * z)

(^/) :: Vec -> Double -> Vec
V3 x y z ^/ k = V3 (x / k) (y / k) (z / k)

-- | A unit quaternion: scalar part, then vector part.
data Quaternion = Quaternion Double Vec
  deriving stock (Eq, Show)

-- | Composition: @a <> b@ rotates by @b@, then by @a@.
instance Semigroup Quaternion where
  Quaternion aw a <> Quaternion bw b = Quaternion (aw * bw - dot a b) (aw *^ b + bw *^ a + cross a b)

-- | No rotation.
instance Monoid Quaternion where
  mempty = Quaternion 1 0

-- | A rotation by an angle (radians) about a unit axis.
axisAngle :: Vec -> Double -> Quaternion
axisAngle axis a = Quaternion (cos (a / 2)) (sin (a / 2) *^ axis)

-- | The direction of a yaw and a pitch, in radians.
dirOf :: Double -> Double -> Vec
dirOf yaw pitch = V3 (-(sin yaw * cos pitch)) (sin pitch) (-(cos yaw * cos pitch))

-- | The yaw of a direction.
yawTo :: Vec -> Double
yawTo v = atan2 (-v.x) (-v.z)

-- | The camera's rotation for a yaw and pitch (three.js order @YXZ@).
look :: Double -> Double -> Quaternion
look yaw pitch = axisAngle up yaw <> axisAngle (V3 1 0 0) pitch

rotate :: Quaternion -> Vec -> Vec
rotate (Quaternion w u) v = v + w *^ t + cross u t
  where
    t = 2 *^ cross u v

conjugate :: Quaternion -> Quaternion
conjugate (Quaternion w v) = Quaternion w (negate v)

-- | The shortest rotation taking one unit vector to another.
fromUnitVectors :: Vec -> Vec -> Quaternion
fromUnitVectors a b
  | r < 1e-9 = Quaternion 0 (normalize (if abs a.x > abs a.z then V3 (-a.y) a.x 0 else V3 0 (-a.z) a.y))
  | otherwise = unit (Quaternion r (cross a b))
  where
    r = dot a b + 1

-- | Turns something held at the origin, from a rotation, so that a ray that leaves it
-- at a point along a unit direction goes through the target.
aiming :: Vec -> Vec -> Quaternion -> Vec -> Quaternion
aiming point along from target = fromUnitVectors (rotate from (normOr up hit)) (normOr up target) <> from
  where
    -- Where the ray is as far from the origin as the target is, before turning.
    -- (A target closer than the point can't be hit.)
    near = dot point along
    hit = point + (sqrt (max 0 (near * near + dot target target - dot point point)) - near) *^ along

-- | A rotation some of the way (0 to 1) from one to another, the short way round.
between :: Quaternion -> Quaternion -> Double -> Quaternion
between (Quaternion aw a) (Quaternion bw b) t = unit (Quaternion ((1 - t) * aw + k * bw) ((1 - t) *^ a + k *^ b))
  where
    k = if aw * bw + dot a b < 0 then -t else t

unit :: Quaternion -> Quaternion
unit (Quaternion w v) = Quaternion (k * w) (k *^ v)
  where
    k = 1 / sqrt (w * w + dot v v)

-- | An angle from -pi to pi.
wrapped :: Double -> Double
wrapped angle = atan2 (sin angle) (cos angle)
