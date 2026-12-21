-- | Exact geometry for the sim: convex polyhedra built from level records, their
-- signed distance, capsule contacts and segment (line of sight) tests.
--
-- Every solid in the game is a convex polyhedron. The renderer draws the same
-- polygons this module collides with ('polyFaces'), so the drawn shape is the
-- collision shape (AGENTS.md section 4, "Exact colliders").
module Mparkour.Geometry (
  -- * Shapes
  Shape (..),
  Poly,
  polyFaces,
  polyMin,
  polyMax,
  shapePoly,
  Plane (..),
  brushPoly,

  -- * Queries
  signedDistance,
  Capsule (..),
  capsuleContact,
  capsuleOverlapsSphere,
  segmentHitsPoly,
  pointSegmentDistance,
) where

import Control.Monad (guard)
import Data.Foldable (toList)
import Data.Foldable1 (foldl1')
import Data.List (nubBy, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Semigroup (sconcat)
import Mparkour.Math

-- | The level's solid shapes. Each is turned into one convex polyhedron
-- ('shapePoly'), which both the physics and the renderer use.
data Shape
  = -- | A box: centre, half extents, and rotation about the vertical axis in radians.
    Box Vec Vec Double
  | -- | A ramp (wedge) in the same box: low at local -z, rising to full height at local +z.
    Ramp Vec Vec Double
  | -- | An upright n-sided prism: centre, radius, half height, sides.
    Prism Vec Double Double Int
  | -- | A diamond (octahedron): centre, horizontal radius, half height. Used for crystals.
    Diamond Vec Double Double
  | -- | A convex brush, as a level editor makes them: the space inside all
    --     its planes. Build it with 'brushPoly' first, which says whether the
    --     planes close a solid.
    Brush [Plane]
  deriving stock (Show, Eq)

-- | A plane bounding a brush: its outward unit normal and offset. The brush
-- is on the side where @n . p <= offset@.
data Plane = Plane Vec Double
  deriving stock (Show, Eq)

-- | One face: the outward unit normal, the plane offset (@n . p == offset@ on
-- the plane), and its corners, counter-clockwise seen from outside.
data Face = Face
  { fNormal :: Vec
  , fOffset :: Double
  , fVerts :: NonEmpty Vec
  , fEdges :: NonEmpty (Vec, Vec)
  }
  deriving stock (Show)

data Poly = Poly
  { pFaces :: NonEmpty Face
  , polyMin :: Vec
  , polyMax :: Vec
  }
  deriving stock (Show)

-- | The faces' corners, counter-clockwise seen from outside, for the renderer.
polyFaces :: Poly -> [[Vec]]
polyFaces = map (toList . (.fVerts)) . toList . (.pFaces)

-- | Builds a convex polyhedron from its faces. Each face's winding is fixed up
-- so its normal points away from the centroid, so faces can be listed in
-- either winding.
mkPoly :: NonEmpty (NonEmpty Vec) -> Poly
mkPoly faces =
  Poly
    { pFaces = fmap face faces
    , polyMin = foldl1' vmin allVerts
    , polyMax = foldl1' vmax allVerts
    }
  where
    allVerts = sconcat faces
    centroid = mean allVerts
    face vs0 =
      let c = mean vs0
          n0 = newell vs0
          (vs, n) = if dot n0 (c - centroid) < 0 then (NE.reverse vs0, negate n0) else (vs0, n0)
       in Face{fNormal = n, fOffset = dot n c, fVerts = vs, fEdges = edges vs}
    -- Newell's method: the polygon's normal, robust for any planar polygon.
    newell vs =
      normalize (sum [V3 ((y1 - y2) * (z1 + z2)) ((z1 - z2) * (x1 + x2)) ((x1 - x2) * (y1 + y2)) | (V3 x1 y1 z1, V3 x2 y2 z2) <- toList (edges vs)])
    mean vs = sum vs ^/ fromIntegral (length vs)

-- | A polygon's edges: each corner with its successor round the polygon.
edges :: NonEmpty a -> NonEmpty (a, a)
edges vs = NE.zip vs (rotate1 vs)

-- | The list from its second element on, then the first.
rotate1 :: NonEmpty a -> NonEmpty a
rotate1 (x :| xs) = foldr NE.cons (x :| []) xs

-- | A polygon from its corners.
polygon :: Vec -> Vec -> Vec -> [Vec] -> NonEmpty Vec
polygon a b c rest = a :| b : c : rest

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
          ( polygon (c 1 (-1) (-1)) (c 1 1 (-1)) (c 1 1 1) [c 1 (-1) 1]
              :| [ polygon (c (-1) (-1) (-1)) (c (-1) (-1) 1) (c (-1) 1 1) [c (-1) 1 (-1)]
                 , polygon (c (-1) 1 (-1)) (c (-1) 1 1) (c 1 1 1) [c 1 1 (-1)]
                 , polygon (c (-1) (-1) (-1)) (c 1 (-1) (-1)) (c 1 (-1) 1) [c (-1) (-1) 1]
                 , polygon (c (-1) (-1) 1) (c 1 (-1) 1) (c 1 1 1) [c (-1) 1 1]
                 , polygon (c (-1) (-1) (-1)) (c (-1) 1 (-1)) (c 1 1 (-1)) [c 1 (-1) (-1)]
                 ]
          )
  Ramp centre half yaw ->
    let c = boxCorner centre half yaw
     in mkPoly
          ( polygon (c (-1) (-1) (-1)) (c 1 (-1) (-1)) (c 1 (-1) 1) [c (-1) (-1) 1]
              :| [ polygon (c (-1) (-1) 1) (c 1 (-1) 1) (c 1 1 1) [c (-1) 1 1]
                 , polygon (c (-1) (-1) (-1)) (c (-1) 1 1) (c 1 1 1) [c 1 (-1) (-1)]
                 , polygon (c 1 (-1) (-1)) (c 1 1 1) (c 1 (-1) 1) []
                 , polygon (c (-1) (-1) (-1)) (c (-1) (-1) 1) (c (-1) 1 1) []
                 ]
          )
  Prism centre r hh n ->
    let ring y = fmap (\i -> let a = 2 * pi * fromIntegral i / fromIntegral n in centre + V3 (r * cos a) y (r * sin a)) (0 :| [1 .. n - 1])
        bottom = ring (-hh)
        top = ring hh
        sides = NE.zipWith (\(a, b) (d, c) -> polygon a b c [d]) (edges bottom) (edges top)
     in mkPoly (top :| NE.reverse bottom : toList sides)
  Brush planes -> fromMaybe (error "shapePoly: the brush's planes don't close a solid") (brushPoly planes)
  Diamond centre r hh ->
    let t = centre + V3 0 hh 0
        b = centre - V3 0 hh 0
        ring = fmap (\i -> let a = pi / 2 * fromIntegral i in centre + V3 (r * cos a) 0 (r * sin a)) (0 :| [1 .. 3 :: Int])
        pairs = edges ring
     in mkPoly (fmap (\(p, q) -> polygon t p q []) pairs <> fmap (\(p, q) -> polygon b q p []) pairs)

-- | The polyhedron inside the planes, if they close a solid with some volume.
-- Planes that don't touch it (redundant ones) are left out.
--
-- Its corners are where three planes meet inside all the others. Each face is
-- the corners on its plane, put in order around their centre.
brushPoly :: [Plane] -> Maybe Poly
brushPoly planes = do
  faces <- nonEmpty (mapMaybe face planes)
  if length faces >= 4 then Just (mkPoly faces) else Nothing
  where
    -- Corners closer than this (in metres) are one corner, and a corner this
    -- close to a plane is on it. Map files store rounded numbers, so corners
    -- where more than three planes meet come out a little apart.
    eps = 1e-4
    indexed = zip [0 :: Int ..] planes
    corners =
      nubBy
        (\a b -> norm (a - b) < eps)
        [ v
        | (i, a) <- indexed
        , (j, b) <- indexed
        , i < j
        , (k, c) <- indexed
        , j < k
        , Just v <- [meet a b c]
        , all (\(Plane n d) -> dot n v - d < eps) planes
        ]
    face (Plane n d) = do
      vs@(v0 :| _) <- nonEmpty [v | v <- corners, abs (dot n v - d) < eps]
      -- Fewer than three corners: the plane only touches an edge or a corner.
      guard (length vs >= 3)
      let c = sum vs ^/ fromIntegral (length vs)
          u = normalize (v0 - c)
          w = cross n u
          angle v = atan2 (dot (v - c) w) (dot (v - c) u)
      nonEmpty (sortOn angle (toList vs))

-- | The point where three planes meet, if they meet in one point.
meet :: Plane -> Plane -> Plane -> Maybe Vec
meet (Plane n1 d1) (Plane n2 d2) (Plane n3 d3)
  | abs det < 1e-9 = Nothing
  | otherwise = Just ((d1 *^ cross n2 n3 + d2 *^ cross n3 n1 + d3 *^ cross n1 n2) ^/ det)
  where
    det = dot n1 (cross n2 n3)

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

-- | The exact signed distance from a point to the polyhedron (negative inside),
-- and the outward direction from the surface to the point.
signedDistance :: Poly -> Vec -> (Double, Vec)
signedDistance poly p = case nonEmpty [closestOnFace face | (dist, face) <- toList faces, dist > 0] of
  -- Inside, the nearest face plane is the nearest surface.
  Nothing -> (d, f.fNormal)
  -- Outside, the closest point is on a face the point is in front of.
  Just candidates ->
    let q = nearest candidates
     in (norm (p - q), normOr f.fNormal (p - q))
  where
    faces = fmap (\face -> (dot face.fNormal p - face.fOffset, face)) poly.pFaces
    -- The face whose plane the point is furthest in front of.
    (d, f) = maximumOn fst faces
    nearest = minimumOn (\x -> norm (p - x))
    closestOnFace face =
      let q0 = p - (dot face.fNormal p - face.fOffset) *^ face.fNormal
          inside = all (\(a, b) -> dot (cross (b - a) (q0 - a)) face.fNormal >= 0) face.fEdges
       in if inside then q0 else nearest (fmap (\(a, b) -> closestOnSegment a b p) face.fEdges)

-- | The first greatest or least element by a key.
maximumOn, minimumOn :: (Ord b) => (a -> b) -> NonEmpty a -> a
maximumOn f = foldl1' (\x y -> if f y > f x then y else x)
minimumOn f = foldl1' (\x y -> if f y < f x then y else x)

-- | A capsule: the segment between its two sphere centres, and its radius.
data Capsule = Capsule Vec Vec Double

-- | How far the capsule sinks into the polyhedron, and the direction that
-- pushes it out, if it touches it.
--
-- The signed distance to a convex set is convex, so along the capsule's
-- segment it has one minimum, found by golden-section search.
capsuleContact :: Capsule -> Poly -> Maybe (Double, Vec)
capsuleContact (Capsule a b r) poly
  | not (aabbOverlap (vmin a b - pad) (vmax a b + pad) poly.polyMin poly.polyMax) = Nothing
  -- A face with the whole capsule further than r in front of its plane
  -- separates them. This is cheap, and catches most of the shapes whose
  -- boxes overlap the capsule's without touching it (the box of a slanted
  -- or curved wall is much bigger than the wall).
  | any separates poly.pFaces = Nothing
  | depth > 0 = Just (depth, normal)
  | otherwise = Nothing
  where
    pad = V3 r r r
    separates face = dot face.fNormal a - face.fOffset >= r && dot face.fNormal b - face.fOffset >= r
    at t = signedDistance poly (a + t *^ (b - a))
    best = goldenMin (fst . at) 0 1 (28 :: Int)
    (d, normal) = minimumOn fst (at 0 :| [at 1, at best])
    depth = r - d

-- | The minimum of a function with one minimum between lo and hi. Each step
-- keeps one of its two inner points as an inner point of the next, so it
-- costs one evaluation of the function.
goldenMin :: (Double -> Double) -> Double -> Double -> Int -> Double
goldenMin f lo0 hi0 = go lo0 hi0 c0 (f c0) d0 (f d0)
  where
    g = (sqrt 5 - 1) / 2
    c0 = hi0 - g * (hi0 - lo0)
    d0 = lo0 + g * (hi0 - lo0)
    go lo hi _ _ _ _ 0 = (lo + hi) / 2
    go lo hi c fc d fd n
      | fc <= fd = let c' = d - g * (d - lo) in go lo d c' (f c') c fc (n - 1)
      | otherwise = let d' = c + g * (hi - c) in go c hi d fd d' (f d') (n - 1)

vmin, vmax :: Vec -> Vec -> Vec
vmin (V3 a b c) (V3 x y z) = V3 (min a x) (min b y) (min c z)
vmax (V3 a b c) (V3 x y z) = V3 (max a x) (max b y) (max c z)

-- | Whether two boxes, each given by its lowest and highest corner, overlap.
aabbOverlap :: Vec -> Vec -> Vec -> Vec -> Bool
aabbOverlap aMin aMax bMin bMax = below aMin bMax && below bMin aMax
  where
    below (V3 a b c) (V3 x y z) = a <= x && b <= y && c <= z

capsuleOverlapsSphere :: Capsule -> Vec -> Double -> Bool
capsuleOverlapsSphere (Capsule a b r) centre radius = pointSegmentDistance a b centre <= r + radius

-- | Whether the segment from a to b passes through the polyhedron (clipping
-- the segment against each face plane).
segmentHitsPoly :: Vec -> Vec -> Poly -> Bool
segmentHitsPoly a b poly
  | not (aabbOverlap (vmin a b) (vmax a b) poly.polyMin poly.polyMax) = False
  | otherwise = go 0 1 (toList poly.pFaces)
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
