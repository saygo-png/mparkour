-- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.
-- editor/README.md says what the entities and textures mean.
--
-- Map units are 32 to a metre, z up; the map's +y is the game's -z.
-- Quake and Valve 220 faces both work.
module Mparkour.MapFile (parseMap, parseAbout) where

import Data.Char (digitToInt, isDigit)
import Data.List (elemIndex)
import Data.Ratio ((%))
import Mparkour.Level
import Mparkour.Prelude

-- | Reads a map, or says what is wrong and on which line.
parseMap :: String -> Either String Level
parseMap src = do
  (file, _) <- block (emptyBlock 0) numbered
  toLevel file.blocks
  where
    numbered = filter (not . skipped . snd) (zip [1 ..] (lines src))
    skipped l = all isSpace l || "//" `isPrefixOf` l

-- | Reads only what the start of a map says of it: a level with nothing but its name, description and difficulty.
parseAbout :: String -> Either String Level
parseAbout src = about (emptyBlock 0){keys = mapMaybe keyValue (takeWhile (`notElem` ["{", "}"]) (drop 1 (dropWhile (/= "{") (lines src))))}

-- * Blocks

-- | What is between braces, one thing to a line: an entity, or a brush in one. The whole file
-- is one too, on line 0.
data Block = Block
  { line :: Int
  , keys :: [(String, String)]
  , faces :: [(Plane, String)]
  -- ^ Each with its texture.
  , blocks :: [Block]
  }

emptyBlock :: Int -> Block
emptyBlock line = Block{line, keys = [], faces = [], blocks = []}

at :: Int -> String -> String
at n msg = "line " <> show n <> ": " <> msg

-- | Reads the rest of a block from the numbered lines, and gives the lines after it.
block :: Block -> [(Int, String)] -> Either String (Block, [(Int, String)])
block b = \case
  []
    | b.line == 0 -> Right (b, [])
    | otherwise -> Left (at b.line "this { doesn't end")
  (n, l) : rest
    | words l == ["{"] -> do
        (inner, afterInner) <- block (emptyBlock n) rest
        block b{blocks = b.blocks ++ [inner]} afterInner
    | words l == ["}"] -> if b.line == 0 then Left (at n "there is a } too many") else Right (b, rest)
    | Just f <- face l -> block b{faces = b.faces ++ [f]} rest
    | Just k <- keyValue l -> block b{keys = b.keys ++ [k]} rest
    | otherwise -> Left (at n ("can't read " <> show l <> ". Is the map saved in the Quake or Valve 220 format?"))

-- | Two quoted strings.
keyValue :: String -> Maybe (String, String)
keyValue l = listToMaybe [(k, v) | (k, l') <- reads l, (v, end) <- reads l', all isSpace end]

-- | Three points (clockwise from outside) and a texture; alignment is skipped.
face :: String -> Maybe (Plane, String)
face l = do
  ("(" : x0 : y0 : z0 : ")" : "(" : x1 : y1 : z1 : ")" : "(" : x2 : y2 : z2 : ")" : texture : _) <- Just (words l)
  p0 <- position [x0, y0, z0]
  p1 <- position [x1, y1, z1]
  p2 <- position [x2, y2, z2]
  let n = cross (p2 - p0) (p1 - p0)
  guard (norm n >= 1e-9)
  Just (Plane (normalize n) (dot (normalize n) p0), texture)

position :: [String] -> Maybe Vec
position s = do
  [x, y, z] <- traverse number s
  Just (V3 x z (negate y) ^/ 32)

-- | Also reads "-.5" and "1.", and is much faster than 'readMaybe', which is left with exponents.
number :: String -> Maybe Double
number = \case
  '-' : rest -> negate <$> number rest
  s
    | null digits || not (all isDigit digits) -> readMaybe s
    -- Doubles hold both of these exactly.
    | value < 2 ^ (53 :: Int) && places <= 22 -> Just (value / 10 ^ places)
    | otherwise -> Just (fromRational (value % 10 ^ places))
    where
      (whole, rest) = break (== '.') s
      decimals = drop 1 rest
      digits = whole <> decimals
      places = length decimals
      value :: (Num a) => a
      value = foldl' (\n d -> 10 * n + fromIntegral (digitToInt d)) 0 digits

-- * The level

toLevel :: [Block] -> Either String Level
toLevel es = do
  world <- maybe (Left "the first entity must be worldspawn") Right (find ((== "worldspawn") . textOf "classname") (take 1 es))
  forM_ es $ \e ->
    check e (textOf "classname" e `elem` ["trigger_kill", "checkpoint", "crystal", "orb_refresh", "orb_required"] ++ groups) $
      "unknown entity " <> show (textOf "classname" e) <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"

  level <- about world
  solids <- traverse solid (concatMap (.blocks) (named groups))
  killZones <- map (.poly) <$> traverse solid (concatMap (.blocks) (named ["trigger_kill"]))

  -- A section is a layer with a checkpoint in it, and the order of the layers is the course's.
  placed <- forM (named ["checkpoint"]) $ \e -> do
    layer <- needed e "a checkpoint must be in a layer of its own, not in the default one. Each section is a layer" (layerOf e)
    place <- optional layer "_tb_layer_sort_index" (readMaybe @Int)
    pure ((place, layer.line), e)
  let ordered = sortOn fst placed
      sections = map (snd . fst) ordered
  distinct placed $ \other -> "the checkpoint on line " <> show other <> " is in the same layer. Each section needs its own"
  checkpoints <- forM ordered $ \(_, e) -> do
    (centre, radius, lowest) <- extent e
    ga <- optional e "ga" $ \s -> if map toLower s == "unlimited" then Just Unlimited else Uses <$> readMaybe s
    pure (Checkpoint (withY lowest centre) radius (fromMaybe (Uses 1) ga) (textOf "hint" e))
  let sectionOf e = needed e ("this " <> textOf "classname" e <> " must be in a layer with a checkpoint") (layerOf e >>= (`elemIndex` sections) . (.line))

  orbs <- forM (named ["orb_refresh", "orb_required"]) $ \e -> do
    (centre, radius, _) <- extent e
    section <- sectionOf e
    let required = textOf "classname" e == "orb_required"
    check e (not required || section + 1 < length checkpoints) "this orb_required is in the last section, so there is no checkpoint for it to open"
    pure (Orb centre radius (if required then RequiredFor (section + 1) else Refresh) section)
  crystalsBy <- forM (named ["crystal"]) $ \e -> do
    pos <- needed e "this crystal needs an origin" =<< optional e "origin" (position . words)
    turn <- Turn <$> sectionOf e <*> (fromMaybe 0 <$> optional e "orbs" readMaybe)
    check e (turn.turnOrbs >= 0) "crystal's orbs can't be negative"
    pure (Crystal pos turn, e)
  -- The crystal can't be in two places at once.
  distinct [(c.crystalTurn, e) | (c, e) <- crystalsBy] $ \other ->
    "the crystal on line " <> show other <> " is in the same section with the same orbs, and only one can be active at a time"

  check world (not (null checkpoints)) "the map has no checkpoint"
  let crystals = map fst crystalsBy
  Right level{solids, crystals, checkpoints, orbs, killZones}
  where
    groups = ["worldspawn", "func_group", "func_detail"]
    named names = filter ((`elem` names) . textOf "classname") es
    -- TrenchBroom puts the id of its group on an entity, or else that of its layer. The
    -- default layer has none.
    layerOf e = maybe (holder "_tb_layer" e) layerOf (holder "_tb_group" e)
    holder kind e = do
      n <- lookup kind e.keys
      find (\g -> textOf "_tb_type" g == kind && textOf "_tb_id" g == n) es

about :: Block -> Either String Level
about world = do
  difficulty <- optional world "difficulty" $ \s -> find ((== map toLower s) . map toLower . difficultyName) every
  Right emptyLevel{levelName = fromMaybe "Untitled" (lookup "name" world.keys), description = textOf "description" world, difficulty}

-- | What there must be, or else an error about a block.
needed :: Block -> String -> Maybe a -> Either String a
needed b msg = maybe (Left (at b.line msg)) Right

-- | Checks that no two blocks have the same key. The message is given the line of the first.
distinct :: (Ord k) => [(k, Block)] -> (Int -> String) -> Either String ()
distinct keyed msg =
  forM_ (zip sorted (drop 1 sorted)) $ \((k, a), (k', b)) -> check b (k /= k') (msg a.line)
  where
    sorted = sortOn fst keyed

check :: Block -> Bool -> String -> Either String ()
check b ok msg = needed b msg (guard ok)

textOf :: String -> Block -> String
textOf k = fromMaybe "" . lookup k . (.keys)

-- | An entity's key, unless it is missing or blank.
optional :: Block -> String -> (String -> Maybe a) -> Either String (Maybe a)
optional e k rd
  | all isSpace v = Right Nothing
  | otherwise = Just <$> needed e ("can't read " <> k <> " " <> show v) (rd v)
  where
    v = textOf k e

solid :: Block -> Either String Solid
solid b = Solid material <$> needed b "this brush doesn't close a solid" (brushPoly (map fst b.faces))
  where
    material = if any (("slippery" `isSuffixOf`) . map toLower . snd) b.faces then Slippery else Ground

-- | The middle of an entity's brushes, half their width across x and z, and their lowest height.
extent :: Block -> Either String (Vec, Double, Double)
extent e =
  traverse solid e.blocks >>= \case
    [] -> Left (at e.line ("this " <> textOf "classname" e <> " needs a brush: its size is the size in the game"))
    s : ss ->
      let lo = foldl' vmin s.poly.polyMin (map (.poly.polyMin) ss)
          hi = foldl' vmax s.poly.polyMax (map (.poly.polyMax) ss)
       in Right (0.5 *^ (lo + hi), (hi.x - lo.x + hi.z - lo.z) / 4, lo.y)
