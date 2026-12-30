-- | What procedural maps are built of.
module Mparkour.Track where

import Data.Set qualified as Set
import Mparkour.Level
import Mparkour.Prelude

-- | A level that grows at its end, and the tiles of ground that are under it.
data Track = Track {level :: Level, paved :: Set (Int, Int)}

-- | One that only has its first checkpoint, in the middle.
begun :: Checkpoint -> Level -> Track
begun start level = pave start.cpCentre Track{level = level{checkpoints = [start]}, paved = Set.empty}

-- | Adds a section: its solids, what kills there, its crystals, its orbs, and the checkpoint at its end.
extended :: [Obstacle] -> [Poly] -> [Vec] -> [Int -> Orb] -> Checkpoint -> Track -> Track
extended obstacles red crystals orbs to t = pave to.cpCentre t{level = longer}
  where
    l = t.level
    longer =
      l
        { solids = l.solids ++ map (Solid Ground . (.poly)) obstacles
        , killZones = l.killZones ++ red
        , crystals = l.crystals ++ crystalsOf (length l.checkpoints - 1) crystals
        , orbs = l.orbs ++ map ($ (length l.checkpoints - 1)) orbs
        , checkpoints = l.checkpoints ++ [to]
        }

-- | The crystals of the section with a number. Each comes after an orb that gives a GA.
crystalsOf :: Int -> [Vec] -> [Crystal]
crystalsOf n places = [Crystal place (Turn n k) | (k, place) <- zip [0 ..] places]

-- | An orb of the section with a number: one that the player needs for its checkpoint, or that gives a GA.
orbTo, refreshOrb :: Double -> Vec -> Int -> Orb
orbTo orbRadius orbCentre n = Orb{orbCentre, orbRadius, orbKind = RequiredFor (n + 1), orbSection = n}
refreshOrb orbRadius orbCentre n = Orb{orbCentre, orbRadius, orbKind = Refresh, orbSection = n}

-- | Makes ground around a point, further than the player can see. It is made of tiles,
-- since the GPU is too imprecise for one that is large enough for a whole course.
pave :: Vec -> Track -> Track
pave (V3 x _ z) t = t{paved = t.paved <> around, level = t.level{solids = t.level.solids ++ map (Solid Ground) new}}
  where
    new = mapMaybe tile (Set.toList (around Set.\\ t.paved))
    around = Set.fromList [(a, b) | a <- inSight x, b <- inSight z]
    inSight c = [index (c - outOfSight) .. index (c + outOfSight)]
    index c = round (c / tileSize)
    tile (a, b) = cuboid 0 (V3 (tileSize * fromIntegral a) (-1) (tileSize * fromIntegral b)) (V3 (tileSize / 2) 1 (tileSize / 2))
    -- Some lines of its grid (2 m).
    tileSize = 120

-- | What gets built this far away can't be seen from anywhere near. The fog hides what is
-- 'fogFar' in front of the camera, which is further from the eye at the edges of the screen:
-- 2.4 times as far in the corners of a 21:9 one. A section's walls can also be some
-- metres closer than where it starts.
outOfSight :: Double
outOfSight = 2.4 * fogFar + 30

-- | A checkpoint by how hard it is: smaller from 0 to 1, and still smaller from there on.
circleAt :: Double -> Vec -> Checkpoint
circleAt h centre = Checkpoint{cpCentre = centre, cpRadius = if h < 1 then lerp 3.5 2 h else max 0.9 (2 * 0.8 ** (h - 1)), cpGa = Uses 1, cpHint = ""}

-- | Whether a solid leaves room around a checkpoint.
clearOf :: Checkpoint -> Obstacle -> Bool
clearOf c o = distanceTo o.poly c.cpCentre > c.cpRadius + 0.5

-- * Solids

-- | An upright box, turned by a yaw: its middle, and half its size to the right, up and
-- forward.
cuboid :: Double -> Vec -> Vec -> Maybe Poly
cuboid yaw middle (V3 right high deep) =
  brushPoly (concatMap sides [(V3 (cos yaw) 0 (-(sin yaw)), right), (up, high), (V3 (sin yaw) 0 (cos yaw), deep)])
  where
    sides (n, half) = [Plane n (dot n middle + half), Plane (negate n) (half - dot n middle)]

-- | A column with so many sides, turned by a yaw: how far those are from its middle at the
-- top, how much further out they go with each metre down, the middle of its top, and its
-- height.
column :: Int -> Double -> Double -> Vec -> Double -> Maybe Poly
column corners yaw wide top tall =
  brushPoly (Plane up top.y : Plane (negate up) (tall - top.y) : map side [1 .. corners])
  where
    side k = Plane n (dot n (top + wide *^ out))
      where
        out = dirOf (yaw + 2 * pi * fromIntegral k / fromIntegral corners) 0
        n = normalize out

-- | A solid, and what checks need to know about it: its heights, and which way its
-- sides face with how far out they are. It is grown by the player's size, so that they are
-- a point, their feet. Slanted sides count as upright ones, out where they reach furthest.
data Obstacle = Obstacle {poly :: Poly, bottom :: Double, top :: Double, faces :: [(Vec, Double)]}

obstacle :: Poly -> Obstacle
obstacle poly = Obstacle{poly, bottom = poly.polyMin.y - standHeight, top = poly.polyMax.y, faces}
  where
    faces =
      [ (out, foldr (max . dot out) (dot out a) (concat (polyFaces poly)) + playerRadius)
      | a : b : c : _ <- polyFaces poly
      , let n = horizontal (cross (b - a) (c - a))
      , norm n > 1e-6
      , let out = normalize n
      ]
