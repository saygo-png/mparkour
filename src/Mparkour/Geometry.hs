{-# OPTIONS_GHC -Wno-orphans #-}

{- | Exact geometry for the sim: convex polyhedra built from level records, their
signed distance, capsule contacts and segment (line of sight) tests.

Every solid in the game is a convex polyhedron. The renderer draws the same
polygons this module collides with ('polyFaces'), so the drawn shape is the
collision shape (AGENTS.md section 4, "Exact colliders").
-}
module Mparkour.Geometry (
  Vec,
  V3 (..),
  withY,
  up,
  dot,
  norm,
  normalize,
  cross,
  (*^),
  (^*),
  (^/),
  normOr,
  lerp,
  clamp01,
  horizontal,

  -- * Shapes
  Shape (..),
  Poly,
  polyFaces,
  polyMin,
  polyMax,
  shapePoly,

  -- * Queries
  signedDistance,
  Capsule (..),
  capsuleContact,
  capsuleOverlapsSphere,
  segmentHitsPoly,
  pointSegmentDistance,
) where

import Data.List (zipWith4)
import GHC.Records (HasField (..))
import Linear (V3 (..), cross, dot, norm, normalize, (*^), (^*), (^/))

-- | A point or vector in metres; y is up.
type Vec = V3 Double

-- The axes as fields (@v.x@, @v.y@, @v.z@), like any record.
instance HasField "x" (V3 a) a where getField (V3 x _ _) = x

instance HasField "y" (V3 a) a where getField (V3 _ y _) = y

instance HasField "z" (V3 a) a where getField (V3 _ _ z) = z

-- | The vector with its height replaced.
withY :: Double -> Vec -> Vec
withY y (V3 x _ z) = V3 x y z

up :: Vec
up = V3 0 1 0

-- | Normalises, or gives the fallback for a (near) zero vector.
normOr :: Vec -> Vec -> Vec
normOr fallback v
  | m < 1e-9 = fallback
  | otherwise = v ^/ m
  where
    m = norm v

lerp :: Double -> Double -> Double -> Double
lerp a b t = a + (b - a) * t

clamp01 :: Double -> Double
clamp01 = max 0 . min 1

horizontal :: Vec -> Vec
horizontal (V3 x _ z) = V3 x 0 z

{- | The level's solid shapes. Each is turned into one convex polyhedron
('shapePoly'), which both the physics and the renderer use.
-}
data Shape
  = -- | A box: centre, half extents, and rotation about the vertical axis in radians.
    Box Vec Vec Double
  | -- | A ramp (wedge) in the same box: low at local -z, rising to full height at local +z.
    Ramp Vec Vec Double
  | -- | An upright n-sided prism: centre, radius, half height, sides.
    Prism Vec Double Double Int
  | -- | A diamond (octahedron): centre, horizontal radius, half height. Used for bots.
    Diamond Vec Double Double
  deriving stock (Show, Eq)

{- | One face: the outward unit normal, the plane offset (@n . p == offset@ on
the plane), and its corners, counter-clockwise seen from outside.
-}
data Face = Face
  { fNormal :: Vec
  , fOffset :: Double
  , fVerts :: [Vec]
  , fEdges :: [(Vec, Vec)]
  }
  deriving stock (Show)

data Poly = Poly
  { pFaces :: [Face]
  , polyMin :: Vec
  , polyMax :: Vec
  }
  deriving stock (Show)

-- | The faces' corners, counter-clockwise seen from outside, for the renderer.
polyFaces :: Poly -> [[Vec]]
polyFaces = map (.fVerts) . (.pFaces)

{- | Builds a convex polyhedron from its faces. Each face's winding is fixed up
so its normal points away from the centroid, so faces can be listed in
either winding.
-}
mkPoly :: [[Vec]] -> Poly
mkPoly faces =
  Poly
    { pFaces = map face faces
    , polyMin = foldr1 vmin allVerts
    , polyMax = foldr1 vmax allVerts
    }
  where
    allVerts = concat faces
    centroid = sum allVerts ^/ fromIntegral (length allVerts)
    face vs0 =
      let c = sum vs0 ^/ fromIntegral (length vs0)
          n0 = newell vs0
          (vs, n) = if dot n0 (c - centroid) < 0 then (reverse vs0, negate n0) else (vs0, n0)
       in Face{fNormal = n, fOffset = dot n c, fVerts = vs, fEdges = zip vs (rotateList vs)}
    -- Newell's method: the polygon's normal, robust for any planar polygon.
    newell vs =
      normalize . sum $
        zipWith
          (\(V3 x1 y1 z1) (V3 x2 y2 z2) -> V3 ((y1 - y2) * (z1 + z2)) ((z1 - z2) * (x1 + x2)) ((x1 - x2) * (y1 + y2)))
          vs
          (rotateList vs)

-- | Each corner's successor round a polygon: the list from its second element on, then the first.
rotateList :: [a] -> [a]
rotateList xs = drop 1 xs ++ take 1 xs

rotateY :: Double -> Vec -> Vec
rotateY a (V3 x y z) = V3 (c * x + s * z) y (c * z - s * x)
  where
    c = cos a
    s = sin a

shapePoly :: Shape -> Poly
shapePoly = \case
  Box centre half yaw ->
    let c = boxCorner centre half yaw
     in mkPoly
          [ [c 1 (-1) (-1), c 1 1 (-1), c 1 1 1, c 1 (-1) 1]
          , [c (-1) (-1) (-1), c (-1) (-1) 1, c (-1) 1 1, c (-1) 1 (-1)]
          , [c (-1) 1 (-1), c (-1) 1 1, c 1 1 1, c 1 1 (-1)]
          , [c (-1) (-1) (-1), c 1 (-1) (-1), c 1 (-1) 1, c (-1) (-1) 1]
          , [c (-1) (-1) 1, c 1 (-1) 1, c 1 1 1, c (-1) 1 1]
          , [c (-1) (-1) (-1), c (-1) 1 (-1), c 1 1 (-1), c 1 (-1) (-1)]
          ]
  Ramp centre half yaw ->
    let c = boxCorner centre half yaw
     in mkPoly
          [ [c (-1) (-1) (-1), c 1 (-1) (-1), c 1 (-1) 1, c (-1) (-1) 1]
          , [c (-1) (-1) 1, c 1 (-1) 1, c 1 1 1, c (-1) 1 1]
          , [c (-1) (-1) (-1), c (-1) 1 1, c 1 1 1, c 1 (-1) (-1)]
          , [c 1 (-1) (-1), c 1 1 1, c 1 (-1) 1]
          , [c (-1) (-1) (-1), c (-1) (-1) 1, c (-1) 1 1]
          ]
  Prism centre r hh n ->
    let ring y = [centre + V3 (r * cos a) y (r * sin a) | i <- [0 .. n - 1], let a = 2 * pi * fromIntegral i / fromIntegral n]
        bottom = ring (-hh)
        top = ring hh
        sides = zipWith4 (\a b c d -> [a, b, c, d]) bottom (rotateList bottom) (rotateList top) top
     in mkPoly (top : reverse bottom : sides)
  Diamond centre r hh ->
    let t = centre + V3 0 hh 0
        b = centre - V3 0 hh 0
        ring = [centre + V3 (r * cos a) 0 (r * sin a) | i <- [0 :: Int .. 3], let a = pi / 2 * fromIntegral i]
        pairs = zip ring (rotateList ring)
     in mkPoly ([[t, p, q] | (p, q) <- pairs] ++ [[b, q, p] | (p, q) <- pairs])

-- | A corner of a box turned about the vertical: each sign picks a side along x, y and z.
boxCorner :: Vec -> Vec -> Double -> Double -> Double -> Double -> Vec
boxCorner centre (V3 hx hy hz) yaw sx sy sz = centre + rotateY yaw (V3 (sx * hx) (sy * hy) (sz * hz))

closestOnSegment :: Vec -> Vec -> Vec -> Vec
closestOnSegment a b p
  | len2 < 1e-12 = a
  | otherwise = a + clamp01 (dot (p - a) ab / len2) *^ ab
  where
    ab = b - a
    len2 = dot ab ab

pointSegmentDistance :: Vec -> Vec -> Vec -> Double
pointSegmentDistance a b p = norm (p - closestOnSegment a b p)

{- | The exact signed distance from a point to the polyhedron (negative inside),
and the outward direction from the surface to the point.
-}
signedDistance :: Poly -> Vec -> (Double, Vec)
signedDistance poly p
  | all ((<= 0) . fst) planes = maximumOn fst planes
  | otherwise =
      -- Outside, the closest point is on a face the point is in front of.
      let candidates = [closestOnFace f | (d, f) <- withFaces, d > 0]
          q = minimumOn (\x -> norm (p - x)) candidates
          dist = norm (p - q)
          frontNormal = snd (maximumOn fst planes)
       in (dist, normOr frontNormal (p - q))
  where
    withFaces = [(dot f.fNormal p - f.fOffset, f) | f <- pFaces poly]
    planes = [(d, f.fNormal) | (d, f) <- withFaces]
    closestOnFace f =
      let q0 = p - (dot f.fNormal p - f.fOffset) *^ f.fNormal
          inside = all (\(a, b) -> dot (cross (b - a) (q0 - a)) f.fNormal >= 0) f.fEdges
       in if inside then q0 else minimumOn (\x -> norm (p - x)) [closestOnSegment a b p | (a, b) <- f.fEdges]

maximumOn, minimumOn :: (Ord b) => (a -> b) -> [a] -> a
maximumOn f = foldr1 (\x y -> if f x >= f y then x else y)
minimumOn f = foldr1 (\x y -> if f x <= f y then x else y)

-- | A capsule: the segment between its two sphere centres, and its radius.
data Capsule = Capsule Vec Vec Double

{- | How far the capsule sinks into the polyhedron, and the direction that
pushes it out, if it touches it.

The signed distance to a convex set is convex, so along the capsule's
segment it has one minimum, found by golden-section search.
-}
capsuleContact :: Capsule -> Poly -> Maybe (Double, Vec)
capsuleContact (Capsule a b r) poly
  | not (aabbOverlap (vmin a b - pad) (vmax a b + pad) poly.polyMin poly.polyMax) = Nothing
  | depth > 0 = Just (depth, normal)
  | otherwise = Nothing
  where
    pad = V3 r r r
    at t = signedDistance poly (a + t *^ (b - a))
    best = goldenMin (fst . at) 0 1 (28 :: Int)
    (d, normal) = minimumOn fst [at 0, at 1, at best]
    depth = r - d

goldenMin :: (Double -> Double) -> Double -> Double -> Int -> Double
goldenMin f = go
  where
    g = (sqrt 5 - 1) / 2
    go lo hi 0 = (lo + hi) / 2
    go lo hi n =
      let c = hi - g * (hi - lo)
          d = lo + g * (hi - lo)
       in if f c <= f d then go lo d (n - 1) else go c hi (n - 1)

vmin, vmax :: Vec -> Vec -> Vec
vmin = liftA2 min
vmax = liftA2 max

-- | Whether two boxes, each given by its lowest and highest corner, overlap.
aabbOverlap :: Vec -> Vec -> Vec -> Vec -> Bool
aabbOverlap aMin aMax bMin bMax = and (liftA2 (<=) aMin bMax) && and (liftA2 (<=) bMin aMax)

capsuleOverlapsSphere :: Capsule -> Vec -> Double -> Bool
capsuleOverlapsSphere (Capsule a b r) centre radius = pointSegmentDistance a b centre <= r + radius

{- | Whether the segment from a to b passes through the polyhedron (clipping
the segment against each face plane).
-}
segmentHitsPoly :: Vec -> Vec -> Poly -> Bool
segmentHitsPoly a b poly
  | not (aabbOverlap (vmin a b) (vmax a b) poly.polyMin poly.polyMax) = False
  | otherwise = go 0 1 (pFaces poly)
  where
    go t0 t1 [] = t0 <= t1
    go t0 t1 (f : fs)
      | da > 0 && db > 0 = False
      | da > 0 && db <= 0 = go (max t0 (da / (da - db))) t1 fs
      | da <= 0 && db > 0 = go t0 (min t1 (da / (da - db))) fs
      | otherwise = go t0 t1 fs
      where
        da = dot f.fNormal a - f.fOffset
        db = dot f.fNormal b - f.fOffset
