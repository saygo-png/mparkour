-- | Exact geometry for the sim: convex polyhedra, signed distance, capsule
-- contacts and line-of-sight tests. The renderer draws the same polygons
-- ('polyFaces') that collide (AGENTS.md section 4).
module Mparkour.Geometry (
  -- * Polyhedra
  Poly,
  polyFaces,
  polyMin,
  polyMax,
  Plane (..),
  brushPoly,
  diamondPoly,

  -- * Queries
  signedDistance,
  Capsule (..),
  capsuleContact,
  capsuleOverlapsSphere,
  segmentHitsPoly,
  topAt,
) where

import Control.Monad (guard)
import Data.Foldable (toList)
import Data.Foldable1 (foldl1')
import Data.List (nubBy, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Data.Semigroup (sconcat)
import Mparkour.Math

-- | A plane bounding a brush: outward unit normal and offset (@n . p <= offset@ inside).
data Plane = Plane Vec Double
  deriving stock (Show, Eq)

-- | One face: outward unit normal, plane offset, and corners (counter-clockwise from outside).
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

-- | The faces' corners, for the renderer.
polyFaces :: Poly -> [[Vec]]
polyFaces = map (toList . (.fVerts)) . toList . (.pFaces)

-- | Builds a convex polyhedron from its faces, in either winding.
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
    newell vs =
      normalize (sum [V3 ((y1 - y2) * (z1 + z2)) ((z1 - z2) * (x1 + x2)) ((x1 - x2) * (y1 + y2)) | (V3 x1 y1 z1, V3 x2 y2 z2) <- toList (edges vs)])
    mean vs = sum vs ^/ fromIntegral (length vs)

edges :: NonEmpty a -> NonEmpty (a, a)
edges vs = NE.zip vs (rotate1 vs)

rotate1 :: NonEmpty a -> NonEmpty a
rotate1 (x :| xs) = foldr NE.cons (x :| []) xs

-- | A diamond (octahedron) around the origin: horizontal radius, half height.
diamondPoly :: Double -> Double -> Poly
diamondPoly r hh = mkPoly (sides (V3 0 hh 0) <> sides (V3 0 (-hh) 0))
  where
    ring = V3 r 0 0 :| [V3 0 0 r, V3 (-r) 0 0, V3 0 0 (-r)]
    sides tip = fmap (\(p, q) -> tip :| [p, q]) (edges ring)

-- | The polyhedron inside the planes, if they close a solid. Redundant planes are dropped.
brushPoly :: [Plane] -> Maybe Poly
brushPoly planes = do
  faces <- nonEmpty (mapMaybe face planes)
  if length faces >= 4 then Just (mkPoly faces) else Nothing
  where
    -- Map files store rounded numbers, so near corners are merged.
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
      guard (length vs >= 3)
      let c = sum vs ^/ fromIntegral (length vs)
          u = normalize (v0 - c)
          w = cross n u
          angle v = atan2 (dot (v - c) w) (dot (v - c) u)
      nonEmpty (sortOn angle (toList vs))

meet :: Plane -> Plane -> Plane -> Maybe Vec
meet (Plane n1 d1) (Plane n2 d2) (Plane n3 d3)
  | abs det < 1e-9 = Nothing
  | otherwise = Just ((d1 *^ cross n2 n3 + d2 *^ cross n3 n1 + d3 *^ cross n1 n2) ^/ det)
  where
    det = dot n1 (cross n2 n3)

closestOnSegment :: Vec -> Vec -> Vec -> Vec
closestOnSegment a b p
  | len2 < 1e-12 = a
  | otherwise = a + clamp01 (dot (p - a) ab / len2) *^ ab
  where
    ab = b - a
    len2 = dot ab ab

-- | Signed distance from a point to the polyhedron (negative inside), and the outward direction.
signedDistance :: Poly -> Vec -> (Double, Vec)
signedDistance poly p = case nearestTo poly p of Near d normal -> (d, normal)

data Near = Near Double Vec

-- | 'signedDistance' as loops that keep their numbers in registers. The sim spends most of
-- its time here.
nearestTo :: Poly -> Vec -> Near
nearestTo poly p
  | outmost <= 0 = Near outmost facing
  | otherwise = let away = p - nearest in Near (norm away) (normOr facing away)
  where
    first :| rest = poly.pFaces
    above face = dot face.fNormal p - face.fOffset
    Near outmost facing = furthest (above first) first.fNormal rest
    furthest !d !n = \case
      [] -> Near d n
      f : fs -> let d' = above f in if d' > d then furthest d' f.fNormal fs else furthest d n fs
    -- The nearest point is on a face that is turned to p.
    nearest = overFaces (1 / 0) p (toList poly.pFaces)
    overFaces !d !q = \case
      [] -> q
      f : fs
        | dist <= 0 -> overFaces d q fs
        | all (\(a, b) -> dot (cross (b - a) (q0 - a)) f.fNormal >= 0) f.fEdges -> closer d q q0 (\d' q' -> overFaces d' q' fs)
        | otherwise -> overEdges d q fs (toList f.fEdges)
        where
          dist = above f
          q0 = p - dist *^ f.fNormal
    overEdges !d !q fs = \case
      [] -> overFaces d q fs
      (a, b) : es -> closer d q (closestOnSegment a b p) (\d' q' -> overEdges d' q' fs es)
    closer d q q' go = let d' = norm (p - q') in if d' < d then go d' q' else go d q

-- | A capsule: segment between sphere centres, and radius.
data Capsule = Capsule Vec Vec Double

-- | Penetration depth and push-out direction, if the capsule touches the polyhedron.
--
-- The distance is convex along the segment, and the direction away from the polyhedron says
-- which way it grows. Where it grows from one end on, that end is the nearest point: so it is
-- for all floors, walls and ceilings. Only an edge or a corner beside the capsule needs a
-- golden-section search.
capsuleContact :: Capsule -> Poly -> Maybe (Double, Vec)
capsuleContact (Capsule a b r) poly
  | not (aabbOverlap (vmin a b - pad) (vmax a b + pad) poly.polyMin poly.polyMax) = Nothing
  -- Cheap separating-plane test, for shapes whose boxes overlap but don't touch.
  | any separates poly.pFaces = Nothing
  | dot normal0 axis >= 0 = touching atA
  | dot normal1 axis <= 0 = touching (if d1 < d0 then atB else atA)
  | otherwise = touching (nearer (nearer atA atB) (at (goldenMin (\t -> case at t of Near d _ -> d) 0 1 (28 :: Int))))
  where
    pad = V3 r r r
    axis = b - a
    separates face = dot face.fNormal a - face.fOffset >= r && dot face.fNormal b - face.fOffset >= r
    at t = nearestTo poly (a + t *^ axis)
    atA@(Near d0 normal0) = at 0
    atB@(Near d1 normal1) = at 1
    nearer x@(Near dx _) y@(Near dy _) = if dy < dx then y else x
    touching (Near d normal) = if d < r then Just (r - d, normal) else Nothing

-- | The minimum of a unimodal function on an interval.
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

aabbOverlap :: Vec -> Vec -> Vec -> Vec -> Bool
aabbOverlap aMin aMax bMin bMax = below aMin bMax && below bMin aMax
  where
    below (V3 a b c) (V3 x y z) = a <= x && b <= y && c <= z

capsuleOverlapsSphere :: Capsule -> Vec -> Double -> Bool
capsuleOverlapsSphere (Capsule a b r) centre radius = norm (centre - closestOnSegment a b centre) <= r + radius

-- | Whether the segment from a to b passes through the polyhedron.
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

-- | How high the polyhedron's top is above this x and z, and the way it faces there.
topAt :: Double -> Double -> Poly -> Maybe (Double, Vec)
topAt x z poly
  | x < poly.polyMin.x || x > poly.polyMax.x || z < poly.polyMin.z || z > poly.polyMax.z = Nothing
  | otherwise = go (1 / 0) up (-(1 / 0)) (toList poly.pFaces)
  where
    go top facing bottom [] = if bottom <= top then Just (top, facing) else Nothing
    go top facing bottom (f : fs)
      | f.fNormal.y > 1e-6 = if height < top then go height f.fNormal bottom fs else go top facing bottom fs
      | f.fNormal.y < -1e-6 = go top facing (max bottom height) fs
      | room < 0 = Nothing
      | otherwise = go top facing bottom fs
      where
        room = f.fOffset - f.fNormal.x * x - f.fNormal.z * z
        height = room / f.fNormal.y
