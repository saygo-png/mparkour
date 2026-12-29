-- | What courses of random sections are built of, for infinite mode and for procedural maps.
module Mparkour.Track where

import Data.Set qualified as Set
import Mparkour.Clearance (Block (..))
import Mparkour.Level
import Mparkour.Prelude

-- | A level that grows at its end, and the tiles of ground that are under it.
data Track = Track {level :: Level, paved :: Set (Int, Int)}

-- | One that only has its first checkpoint, in the middle.
begun :: Checkpoint -> Level -> Track
begun start level = pave start.cpCentre Track{level = level{checkpoints = [start]}, paved = Set.empty}

-- | Adds a section: its solids, where its floor kills, its crystal and the checkpoint at its end.
extended :: [Obstacle] -> [Poly] -> Vec -> Checkpoint -> Track -> Track
extended obstacles red crystal to t = pave to.cpCentre t{level = longer}
  where
    l = t.level
    longer =
      l
        { solids = l.solids ++ map (Solid Ground . (.poly)) obstacles
        , killZones = l.killZones ++ map (Solid Ground) red
        , crystals = l.crystals ++ [Crystal crystal (Turn (length l.checkpoints - 1) 0)]
        , checkpoints = l.checkpoints ++ [to]
        }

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

-- | One of these, by a number from 0 to 1.
pick :: Double -> a -> [a] -> a
pick r x xs = fromMaybe x (listToMaybe (drop (floor (r * fromIntegral (length xs + 1))) (x : xs)))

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
column :: Int -> Double -> Double -> Double -> Vec -> Double -> Maybe Poly
column corners yaw wide slant top tall =
  brushPoly (Plane up top.y : Plane (negate up) (tall - top.y) : map side [1 .. corners])
  where
    side k = Plane n (dot n (top + wide *^ out))
      where
        out = dirOf (yaw + 2 * pi * fromIntegral k / fromIntegral corners) 0
        n = normalize (withY slant out)

-- | What a checkpoint above the ground stands on: a slab on a pole, or a column with so many sides.
-- Takes its yaw, how far out its sides are, and how much further out with each metre down.
standOf :: Maybe Int -> Double -> Double -> Double -> Checkpoint -> [Maybe Poly]
standOf corners yaw wide slant c
  | tall <= 0 = []
  | Just n <- corners = [column n yaw wide slant c.cpCentre tall]
  | otherwise = [column 8 yaw wide 0 c.cpCentre 0.6, column 6 yaw 0.7 0 (c.cpCentre - V3 0 0.6 0) (tall - 0.6)]
  where
    tall = c.cpCentre.y

-- | How far flights are kept away from solids and from a checkpoint's edge.
margin :: Double
margin = 0.25

-- | A solid, and what checks need to know about it: its heights, and which way its
-- sides face with how far out they are. It is grown by the player's size, so that they are
-- a point, their feet. Slanted sides count as upright ones, out where they reach furthest.
data Obstacle = Obstacle {poly :: Poly, block :: Block, faces :: [(Vec, Double)]}

obstacle :: Poly -> Obstacle
obstacle poly = Obstacle{poly, block = Block{bottom = poly.polyMin.y - standHeight - margin, top = poly.polyMax.y}, faces}
  where
    faces =
      [ (out, foldr (max . dot out) (dot out a) (concat (polyFaces poly)) + playerRadius + margin)
      | a : b : c : _ <- polyFaces poly
      , let n = horizontal (cross (b - a) (c - a))
      , norm n > 1e-6
      , let out = normalize n
      ]
