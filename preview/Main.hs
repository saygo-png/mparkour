-- | Draws a map's preview for the map selection: reads the @.map@ from stdin and writes a
-- PPM image to stdout. web/build-site.sh runs it on every map.
--
-- It follows a ray per pixel, which needs no GPU or browser in the build.
module Main (main) where

import Data.ByteString.Builder (Builder, hPutBuilder, string7, word8)
import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.MapFile (parseMap)
import Mparkour.Math
import Mparkour.Scheme
import System.Exit (die)
import System.IO (hSetBinaryMode, stdout)

main :: IO ()
main = do
  level <- either die pure . parseMap =<< getContents
  hSetBinaryMode stdout True
  hPutBuilder stdout (string7 ("P6\n" <> show width <> " " <> show height <> "\n255\n") <> picture level)

-- | In pixels. web/build-site.sh halves it, which smooths the edges.
width, height :: Int
width = 960
height = 540

-- | How wide a pixel is, a metre ahead.
pixelSize :: Double
pixelSize = 1.5 / fromIntegral width

picture :: Level -> Builder
picture level = foldMap pixel [ray (fromIntegral x) (fromIntegral y) | y <- [1 .. height], x <- [1 .. width]]
  where
    (eye, target) = viewpoint level
    ahead = normalize (target - eye)
    right = normalize (cross ahead up)
    things = thingsOf level
    ray x y = normalize (ahead + across x width *^ right - across y height *^ cross right ahead)
    -- How far a pixel is from the middle, a metre ahead.
    across at size = pixelSize * (at - fromIntegral size / 2)
    pixel dir = let V3 r g b = seen things eye dir in foldMap (word8 . round) [r, g, b]

-- | Where to look from, and at what: past the start to the next checkpoint, from behind and
-- above, from the side where nothing is in the way. If there is none, from the start itself.
viewpoint :: Level -> (Vec, Vec)
viewpoint level = fromMaybe (start + 1.6 *^ up, start + 20 *^ along + up) (find clear [from (-1), from 1])
  where
    (start, next) = case map (.cpCentre) level.checkpoints of
      a : b : _ -> (a, b)
      centres -> (sum centres, sum centres)
    along = normOr (V3 0 0 (-1)) (horizontal (next - start))
    aside = cross along up
    from side = (start - 14 *^ along + (13 * side) *^ aside + 11 *^ up, start + 20 *^ along + 2 *^ up)
    clear (eye, _) = not (any (\s -> segmentHitsPoly eye (start + up) s.poly) level.solids)

-- | Something to see: where a ray from a point in a direction meets it, if it does.
type Thing = Vec -> Vec -> Maybe Hit

data Hit = Hit
  { distance :: Double
  , paint :: Vec
  , opacity :: Double
  }

thingsOf :: Level -> [Thing]
thingsOf level =
  [convex 1 (surface s.material) s.poly | s <- level.solids]
    ++ [convex 0.35 (plain Red) z.poly | z <- level.killZones]
    ++ [convex 1 (plain (if c.crystalTurn == Turn 0 0 then Yellow else Gray)) crystalPoly . subtract c.crystalPos | c <- level.crystals]
    ++ [sphere (rgb (colour (if o.orbKind == Refresh then Blue else Purple))) o | o <- level.orbs]
    ++ [circle (rgb (colour (if i == 0 then Aqua else Green))) c | (i, c) <- zip [0 :: Int ..] level.checkpoints]
  where
    plain role _ _ _ = rgb (colour role)

-- | The colour that a ray sees: the nearest solid thing, and what is see-through before it.
seen :: [Thing] -> Vec -> Vec -> Vec
seen things eye dir = foldl' (\behind h -> mix h.opacity behind (inFog h)) (inFog nearest) [h | h <- hits, h.opacity < 1, h.distance < nearest.distance]
  where
    hits = mapMaybe (\thing -> thing eye dir) things
    nearest = foldl' (\a b -> if b.distance < a.distance then b else a) (Hit 1e9 background 1) (filter ((== 1) . (.opacity)) hits)
    inFog h = mix (clamp01 ((h.distance - 60) / 240)) h.paint background
    background = rgb (colour Bg)

-- | A convex solid. The paint depends on the way a face looks, the place, and how wide a pixel is there.
convex :: Double -> (Vec -> Vec -> Double -> Vec) -> Poly -> Thing
convex opacity paint poly = \eye dir -> go eye dir 0 up (1 / 0) faces
  where
    faces = [(n, dot n a) | a : b : c : _ <- polyFaces poly, let n = normalize (cross (b - a) (c - a))]
    go eye dir enter facing _ []
      | enter > 0 = Just (Hit enter (paint facing (eye + enter *^ dir) (pixelSize * enter / max 0.01 (-(dot facing dir)))) opacity)
      | otherwise = Nothing
    go eye dir enter facing leave ((n, d) : rest)
      | speed == 0 = if gap < 0 then Nothing else go eye dir enter facing leave rest
      | max enter' enter > min leave' leave = Nothing
      | speed < 0 && t > enter = go eye dir t n leave rest
      | otherwise = go eye dir enter facing leave' rest
      where
        speed = dot n dir
        gap = d - dot n eye
        t = gap / speed
        enter' = if speed < 0 then t else enter
        leave' = if speed > 0 then min t leave else leave

sphere :: Vec -> Orb -> Thing
sphere paint o eye dir
  | inside < 0 || t < 0 = Nothing
  | otherwise = Just (Hit t paint 1)
  where
    middle = dot (o.orbCentre - eye) dir
    aside = o.orbCentre - eye - middle *^ dir
    inside = o.orbRadius * o.orbRadius - dot aside aside
    t = middle - sqrt inside

circle :: Vec -> Checkpoint -> Thing
circle paint c eye dir
  | t > 0 && norm (eye + t *^ dir - c.cpCentre) < c.cpRadius = Just (Hit (t - 0.05) paint 0.6)
  | otherwise = Nothing
  where
    t = (c.cpCentre.y - eye.y) / dir.y

-- | Lit from above, with the ground's grid as the game has it: lines every 2 m, and stronger ones every 10 m.
surface :: Material -> Vec -> Vec -> Double -> Vec
surface material facing at pixel =
  (0.75 + 0.4 * clamp01 (dot facing (normalize (V3 0.4 1 0.25)))) *^ case material of
    Slippery -> rgb (colour Slick)
    Ground -> foldl' grid (rgb (colour Bg1)) [(2, 0.0625, Bg2), (10, 0.125, Bg3)]
  where
    grid behind (every, wide, role) = mix (foldl' max 0 (map (line every wide) onFace)) behind (rgb (colour role))
    -- The share of the pixel that is line.
    line every wide x = let drawn = max wide pixel in if abs (x - every * fromIntegral (round (x / every) :: Int)) < drawn / 2 then wide / drawn else 0
    onFace
      | abs facing.y > 0.7 = [at.x, at.z]
      | abs facing.x > 0.7 = [at.y, at.z]
      | otherwise = [at.x, at.y]

colour :: Role -> Colour
colour = colourOf (fromMaybe [] (lookup defaultScheme builtIn))

-- | A colour's channels, to calculate with.
rgb :: Colour -> Vec
rgb c = V3 (channel 65536) (channel 256) (channel 1)
  where
    channel unit' = fromIntegral (c `div` unit' `mod` 256)

mix :: Double -> Vec -> Vec -> Vec
mix t a b = a + t *^ (b - a)
