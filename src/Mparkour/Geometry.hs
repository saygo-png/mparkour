{- | Exact geometry for the sim: convex polyhedra built from level records, their
signed distance, capsule contacts and segment (line of sight) tests.

Every solid in the game is a convex polyhedron. The renderer draws the same
polygons this module collides with ('polyFaces'), so the drawn shape is the
collision shape (AGENTS.md section 4, "Exact colliders").
-}
module Mparkour.Geometry (
  V3,
  Vector3 (..),
  v3,
  up,
  vdot,
  vmag,
  vnormalise,
  vcross,
  (*|),
  (|*),
  (|/),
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
import Data.Vector.Class (vdot, vmag, vnormalise, (*|), (|*), (|/))
import Data.Vector.V3 (Vector3 (..), vcross)

type V3 = Vector3

v3 :: Double -> Double -> Double -> V3
v3 = Vector3

up :: V3
up = Vector3 0 1 0

-- | Normalises, or gives the fallback for a (near) zero vector.
normOr :: V3 -> V3 -> V3
normOr fallback v
  | m < 1e-9 = fallback
  | otherwise = v |/ m
  where
    m = vmag v

lerp :: Double -> Double -> Double -> Double
lerp a b t = a + (b - a) * t

clamp01 :: Double -> Double
clamp01 = max 0 . min 1

horizontal :: V3 -> V3
horizontal (Vector3 x _ z) = Vector3 x 0 z

{- | The level's solid shapes. Each is turned into one convex polyhedron
('shapePoly'), which both the physics and the renderer use.
-}
data Shape
  = -- | A box: centre, half extents, and rotation about the vertical axis in radians.
    Box V3 V3 Double
  | -- | A ramp (wedge) in the same box: low at local -z, rising to full height at local +z.
    Ramp V3 V3 Double
  | -- | An upright n-sided prism: centre, radius, half height, sides.
    Prism V3 Double Double Int
  | -- | A diamond (octahedron): centre, horizontal radius, half height. Used for bots.
    Diamond V3 Double Double
  deriving stock (Show, Eq)

{- | One face: the outward unit normal, the plane offset (@n . p == offset@ on
the plane), and its corners, counter-clockwise seen from outside.
-}
data Face = Face
  { fNormal :: V3
  , fOffset :: Double
  , fVerts :: [V3]
  , fEdges :: [(V3, V3)]
  }
  deriving stock (Show)

data Poly = Poly
  { pFaces :: [Face]
  , polyMin :: V3
  , polyMax :: V3
  }
  deriving stock (Show)

-- | The faces' corners, counter-clockwise seen from outside, for the renderer.
polyFaces :: Poly -> [[V3]]
polyFaces = map (.fVerts) . (.pFaces)

{- | Builds a convex polyhedron from its faces. Each face's winding is fixed up
so its normal points away from the centroid, so faces can be listed in
either winding.
-}
mkPoly :: [[V3]] -> Poly
mkPoly faces =
  Poly
    { pFaces = map face faces
    , polyMin = foldr1 vmin allVerts
    , polyMax = foldr1 vmax allVerts
    }
  where
    allVerts = concat faces
    centroid = sum allVerts |/ fromIntegral (length allVerts)
    face vs0 =
      let c = sum vs0 |/ fromIntegral (length vs0)
          n0 = newell vs0
          (vs, n) = if vdot n0 (c - centroid) < 0 then (reverse vs0, negate n0) else (vs0, n0)
       in Face{fNormal = n, fOffset = vdot n c, fVerts = vs, fEdges = zip vs (rotateList vs)}
    -- Newell's method: the polygon's normal, robust for any planar polygon.
    newell vs =
      vnormalise . sum $
        zipWith
          (\(Vector3 x1 y1 z1) (Vector3 x2 y2 z2) -> Vector3 ((y1 - y2) * (z1 + z2)) ((z1 - z2) * (x1 + x2)) ((x1 - x2) * (y1 + y2)))
          vs
          (rotateList vs)

-- | Each corner's successor round a polygon: the list from its second element on, then the first.
rotateList :: [a] -> [a]
rotateList xs = drop 1 xs ++ take 1 xs

rotateY :: Double -> V3 -> V3
rotateY a (Vector3 x y z) = Vector3 (c * x + s * z) y (c * z - s * x)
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
    let ring y = [centre + Vector3 (r * cos a) y (r * sin a) | i <- [0 .. n - 1], let a = 2 * pi * fromIntegral i / fromIntegral n]
        bottom = ring (-hh)
        top = ring hh
        sides = zipWith4 (\a b c d -> [a, b, c, d]) bottom (rotateList bottom) (rotateList top) top
     in mkPoly (top : reverse bottom : sides)
  Diamond centre r hh ->
    let t = centre + Vector3 0 hh 0
        b = centre - Vector3 0 hh 0
        ring = [centre + Vector3 (r * cos a) 0 (r * sin a) | i <- [0 :: Int .. 3], let a = pi / 2 * fromIntegral i]
        pairs = zip ring (rotateList ring)
     in mkPoly ([[t, p, q] | (p, q) <- pairs] ++ [[b, q, p] | (p, q) <- pairs])

-- | A corner of a box turned about the vertical: each sign picks a side along x, y and z.
boxCorner :: V3 -> V3 -> Double -> Double -> Double -> Double -> V3
boxCorner centre (Vector3 hx hy hz) yaw sx sy sz = centre + rotateY yaw (Vector3 (sx * hx) (sy * hy) (sz * hz))

closestOnSegment :: V3 -> V3 -> V3 -> V3
closestOnSegment a b p
  | len2 < 1e-12 = a
  | otherwise = a + clamp01 (vdot (p - a) ab / len2) *| ab
  where
    ab = b - a
    len2 = vdot ab ab

pointSegmentDistance :: V3 -> V3 -> V3 -> Double
pointSegmentDistance a b p = vmag (p - closestOnSegment a b p)

{- | The exact signed distance from a point to the polyhedron (negative inside),
and the outward direction from the surface to the point.
-}
signedDistance :: Poly -> V3 -> (Double, V3)
signedDistance poly p
  | all ((<= 0) . fst) planes = maximumOn fst planes
  | otherwise =
      -- Outside, the closest point is on a face the point is in front of.
      let candidates = [closestOnFace f | (d, f) <- withFaces, d > 0]
          q = minimumOn (\x -> vmag (p - x)) candidates
          dist = vmag (p - q)
          frontNormal = snd (maximumOn fst planes)
       in (dist, normOr frontNormal (p - q))
  where
    withFaces = [(vdot f.fNormal p - f.fOffset, f) | f <- pFaces poly]
    planes = [(d, f.fNormal) | (d, f) <- withFaces]
    closestOnFace f =
      let q0 = p - (vdot f.fNormal p - f.fOffset) *| f.fNormal
          inside = all (\(a, b) -> vdot (vcross (b - a) (q0 - a)) f.fNormal >= 0) f.fEdges
       in if inside then q0 else minimumOn (\x -> vmag (p - x)) [closestOnSegment a b p | (a, b) <- f.fEdges]

maximumOn, minimumOn :: (Ord b) => (a -> b) -> [a] -> a
maximumOn f = foldr1 (\x y -> if f x >= f y then x else y)
minimumOn f = foldr1 (\x y -> if f x <= f y then x else y)

-- | A capsule: the segment between its two sphere centres, and its radius.
data Capsule = Capsule V3 V3 Double

{- | How far the capsule sinks into the polyhedron, and the direction that
pushes it out, if it touches it.

The signed distance to a convex set is convex, so along the capsule's
segment it has one minimum, found by golden-section search.
-}
capsuleContact :: Capsule -> Poly -> Maybe (Double, V3)
capsuleContact (Capsule a b r) poly
  | not (aabbOverlap (vmin a b - pad) (vmax a b + pad) poly.polyMin poly.polyMax) = Nothing
  | depth > 0 = Just (depth, normal)
  | otherwise = Nothing
  where
    pad = Vector3 r r r
    at t = signedDistance poly (a + t *| (b - a))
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

vmin, vmax :: V3 -> V3 -> V3
vmin (Vector3 a b c) (Vector3 x y z) = Vector3 (min a x) (min b y) (min c z)
vmax (Vector3 a b c) (Vector3 x y z) = Vector3 (max a x) (max b y) (max c z)

aabbOverlap :: V3 -> V3 -> V3 -> V3 -> Bool
aabbOverlap (Vector3 ax0 ay0 az0) (Vector3 ax1 ay1 az1) (Vector3 bx0 by0 bz0) (Vector3 bx1 by1 bz1) =
  ax0 <= bx1 && bx0 <= ax1 && ay0 <= by1 && by0 <= ay1 && az0 <= bz1 && bz0 <= az1

capsuleOverlapsSphere :: Capsule -> V3 -> Double -> Bool
capsuleOverlapsSphere (Capsule a b r) centre radius = pointSegmentDistance a b centre <= r + radius

{- | Whether the segment from a to b passes through the polyhedron (clipping
the segment against each face plane).
-}
segmentHitsPoly :: V3 -> V3 -> Poly -> Bool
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
        da = vdot f.fNormal a - f.fOffset
        db = vdot f.fNormal b - f.fOffset
