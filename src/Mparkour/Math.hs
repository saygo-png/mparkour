-- | The small amount of vector and rotation maths the game needs: 3D vectors,
-- and unit quaternions for the view (the camera's look rotation, and the wand
-- and beam that turn toward a crystal). The quaternion conventions match three.js,
-- so results can be handed to it directly.
module Mparkour.Math (
  -- * Scalars
  lerp,
  clamp01,

  -- * Vectors
  V3 (..),
  Vec,
  up,
  withY,
  horizontal,
  dot,
  cross,
  norm,
  normalize,
  normOr,
  (*^),
  (^*),
  (^/),

  -- * Rotations
  Quaternion (..),
  axisAngle,
  look,
  rotate,
  conjugate,
  fromUnitVectors,
  slerp,
) where

import GHC.Records (HasField (..))

lerp :: Double -> Double -> Double -> Double
lerp a b t = a + (b - a) * t

clamp01 :: Double -> Double
clamp01 = max 0 . min 1

-- | A 3D vector. Arithmetic works per axis.
data V3 a = V3 a a a
  deriving stock (Eq, Show, Functor, Foldable)

instance Applicative V3 where
  pure a = V3 a a a
  V3 f g h <*> V3 x y z = V3 (f x) (g y) (h z)

-- The arithmetic is written out per axis, not with 'liftA2' and 'sum':
-- collision runs it thousands of times a tick, and the unoptimized build
-- (`nix run .#dev`) doesn't inline the class methods those go through.
instance (Num a) => Num (V3 a) where
  V3 a b c + V3 x y z = V3 (a + x) (b + y) (c + z)
  V3 a b c - V3 x y z = V3 (a - x) (b - y) (c - z)
  V3 a b c * V3 x y z = V3 (a * x) (b * y) (c * z)
  negate (V3 x y z) = V3 (negate x) (negate y) (negate z)
  abs = fmap abs
  signum = fmap signum
  fromInteger = pure . fromInteger

-- The axes as fields (@v.x@, @v.y@, @v.z@), like any record.
instance HasField "x" (V3 a) a where getField (V3 x _ _) = x

instance HasField "y" (V3 a) a where getField (V3 _ y _) = y

instance HasField "z" (V3 a) a where getField (V3 _ _ z) = z

-- | A point or vector in metres; y is up.
type Vec = V3 Double

up :: Vec
up = V3 0 1 0

-- | The vector with its height replaced.
withY :: Double -> Vec -> Vec
withY y (V3 x _ z) = V3 x y z

horizontal :: Vec -> Vec
horizontal (V3 x _ z) = V3 x 0 z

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

infixl 7 *^, ^*, ^/

(*^) :: Double -> Vec -> Vec
k *^ V3 x y z = V3 (k * x) (k * y) (k * z)

(^*) :: Vec -> Double -> Vec
V3 x y z ^* k = V3 (x * k) (y * k) (z * k)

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

-- | The camera's rotation for a yaw and pitch: yaw about the vertical, then
-- pitch about the camera's own x axis (three.js Euler order @YXZ@).
look :: Double -> Double -> Quaternion
look yaw pitch = axisAngle up yaw <> axisAngle (V3 1 0 0) pitch

rotate :: Quaternion -> Vec -> Vec
rotate (Quaternion w u) v = v + w *^ t + cross u t
  where
    t = 2 *^ cross u v

-- | The opposite rotation.
conjugate :: Quaternion -> Quaternion
conjugate (Quaternion w v) = Quaternion w (negate v)

-- | The shortest rotation taking one unit vector to another.
fromUnitVectors :: Vec -> Vec -> Quaternion
fromUnitVectors a b
  -- Opposite: half a turn about any axis at right angles to a.
  | r < 1e-9 = Quaternion 0 (normalize (if abs a.x > abs a.z then V3 (-a.y) a.x 0 else V3 0 (-a.z) a.y))
  | otherwise = unit (Quaternion r (cross a b))
  where
    r = dot a b + 1

-- | Spherical interpolation, the short way round: @t = 0@ is the first, 1 the second.
slerp :: Quaternion -> Quaternion -> Double -> Quaternion
slerp a b0 t
  | cosHalf >= 1 = a
  | sinHalf < 1e-6 = unit (mix (1 - t) t)
  | otherwise = mix (sin ((1 - t) * half) / sinHalf) (sin (t * half) / sinHalf)
  where
    -- q and -q are the same rotation: take the one nearer a.
    d = qdot a b0
    (b, cosHalf) = if d < 0 then (scale (-1) b0, -d) else (b0, d)
    sinHalf = sqrt (1 - cosHalf * cosHalf)
    half = atan2 sinHalf cosHalf
    mix ka kb = add (scale ka a) (scale kb b)
    add (Quaternion aw av) (Quaternion bw bv) = Quaternion (aw + bw) (av + bv)

scale :: Double -> Quaternion -> Quaternion
scale k (Quaternion w v) = Quaternion (k * w) (k *^ v)

qdot :: Quaternion -> Quaternion -> Double
qdot (Quaternion aw a) (Quaternion bw b) = aw * bw + dot a b

unit :: Quaternion -> Quaternion
unit q = scale (1 / sqrt (qdot q q)) q
