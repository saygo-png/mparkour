-- | Exact geometry of convex polyhedra. The renderer draws the same polygons that collide.
module Mparkour.Geometry where

import Data.List (nubBy)
import Mparkour.Prelude

-- | A plane bounding a brush: outward unit normal and offset (@n . p <= offset@ inside).
data Plane = Plane Vec Double

-- | One face: outward unit normal, plane offset, and corners (counter-clockwise from outside).
data Face = Face {fNormal :: Vec, fOffset :: Double, fVerts :: [Vec], fEdges :: [(Vec, Vec)]}

data Poly = Poly {pFaces :: [Face], polyMin :: Vec, polyMax :: Vec}

polyFaces :: Poly -> [[Vec]]
polyFaces = map (.fVerts) . (.pFaces)

-- | The polyhedron inside the planes, if they close a solid. Redundant planes are dropped.
brushPoly :: [Plane] -> Maybe Poly
brushPoly planes
  | length faces >= 4 = Just Poly{pFaces = faces, polyMin, polyMax}
  | otherwise = Nothing
  where
    faces =
      [ Face{fNormal = n, fOffset = d, fVerts = vs, fEdges = zip vs (drop 1 vs ++ vs)}
      | Plane n d <- planes
      , let vs = around n [v | v <- corners, abs (dot n v - d) < eps]
      , length vs >= 3
      ]
    (polyMin, polyMax) = boxOf corners
    -- Map files store rounded numbers, so near corners are merged.
    eps = 1e-4
    corners =
      nubBy
        (\a b -> norm (a - b) < eps)
        [ v
        | a@(Plane na _) : others <- tails planes
        , b@(Plane nb _) : more <- tails others
        , let edge = cross na nb
        , c@(Plane nc _) <- more
        , -- Planes that don't meet in a point. All sides of a cylinder are parallel to its axis, so this drops most.
        abs (dot edge nc) >= 1e-9
        , let v = meet a b c
        , all (\(Plane n d) -> dot n v - d < eps) planes
        ]
    -- In order, counter-clockwise about a normal.
    around n vs = sortOn (\v -> atan2 (dot (v - middle) (cross n right)) (dot (v - middle) right)) vs
      where
        middle = sum vs ^/ fromIntegral (length vs)
        right = normalize (sum (take 1 vs) - middle)
    meet (Plane n1 d1) (Plane n2 d2) (Plane n3 d3) = (d1 *^ cross n2 n3 + d2 *^ cross n3 n1 + d3 *^ cross n1 n2) ^/ dot n1 (cross n2 n3)

closestOnSegment :: Vec -> Vec -> Vec -> Vec
closestOnSegment a b p
  | len2 < 1e-12 = a
  | otherwise = a + clamp01 (dot (p - a) ab / len2) *^ ab
  where
    ab = b - a
    len2 = dot ab ab

-- | The signed distance from a point to the polyhedron (negative inside).
distanceTo :: Poly -> Vec -> Double
distanceTo poly p = case nearestTo poly p of Near d _ -> d

-- | A signed distance, and the outward direction.
data Near = Near Double Vec

-- | The loops keep their numbers in registers: the sim spends most of its time here.
nearestTo :: Poly -> Vec -> Near
nearestTo poly p
  | outmost <= 0 = Near outmost facing
  | otherwise = let away = p - nearest in Near (norm away) (normOr facing away)
  where
    above face = dot face.fNormal p - face.fOffset
    Near outmost facing = furthest (-(1 / 0)) up poly.pFaces
    furthest !d !n = \case
      [] -> Near d n
      f : fs -> let d' = above f in if d' > d then furthest d' f.fNormal fs else furthest d n fs
    -- The nearest point is on a face that is turned to p.
    nearest = overFaces (1 / 0) p poly.pFaces
    overFaces !d !q = \case
      [] -> q
      f : fs
        | dist <= 0 -> overFaces d q fs
        | all (\(a, b) -> dot (cross (b - a) (q0 - a)) f.fNormal >= 0) f.fEdges -> closer d q q0 (\d' q' -> overFaces d' q' fs)
        | otherwise -> overEdges d q fs f.fEdges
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

-- | Whether a polyhedron is this close to the box around some places, seen from above.
isBeside :: Double -> [Vec] -> Poly -> Bool
isBeside room places poly = and [any ((> axis poly.polyMin - room) . axis) places && any ((< axis poly.polyMax + room) . axis) places | axis <- [(.x), (.z)]]

capsuleOverlapsSphere :: Capsule -> Vec -> Double -> Bool
capsuleOverlapsSphere (Capsule a b r) centre radius = norm (centre - closestOnSegment a b centre) <= r + radius

-- | Whether the segment from a to b passes through the polyhedron.
segmentHitsPoly :: Vec -> Vec -> Poly -> Bool
segmentHitsPoly a b poly
  | not (aabbOverlap (vmin a b) (vmax a b) poly.polyMin poly.polyMax) = False
  | otherwise = go 0 1 poly.pFaces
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

-- | When something that moves in a straight line enters the polyhedron, from where it is at 0 and its speed, and the way
-- the surface faces there.
entry :: Vec -> Vec -> Poly -> Maybe (Double, Vec)
entry at speed poly = go (-(1 / 0)) up (1 / 0) poly.pFaces
  where
    go !enters !facing !leaves = \case
      [] -> (enters, facing) <$ guard (enters < leaves)
      f : fs
        | along < 0 -> if t > enters then go t f.fNormal leaves fs else go enters facing leaves fs
        | along > 0 -> go enters facing (min leaves t) fs
        | otherwise -> guard (room >= 0) *> go enters facing leaves fs
        where
          along = dot f.fNormal speed
          room = f.fOffset - dot f.fNormal at
          t = room / along
