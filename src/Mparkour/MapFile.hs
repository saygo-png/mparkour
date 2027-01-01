-- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.
-- editor/README.md says what the entities and textures mean.
--
-- Map units are 32 to a metre, z up; the map's +y is the game's -z.
-- Quake and Valve 220 faces both work.
module Mparkour.MapFile (parseMap, parseAbout) where

import Data.Char (digitToInt, isDigit)
import Data.List (elemIndex)
import Data.Ratio ((%))
import Data.Text qualified as T
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Track (standOf)

-- | Reads a map, or says what is wrong and on which line.
parseMap :: Text -> Either Text Level
parseMap src = do
  (file, _) <- block (emptyBlock 0) numbered
  toLevel file.blocks
  where
    numbered = filter (not . skipped . snd) (zip [1 ..] (lines src))
    skipped l = isBlank l || "//" `T.isPrefixOf` l

-- | Reads only what the start of a map says of it: a level with nothing but its name, description and difficulty.
parseAbout :: Text -> Either Text Level
parseAbout src = about (emptyBlock 0){keys = mapMaybe keyValue (takeWhile ((`notElem` [["{"], ["}"]]) . words) (drop 1 (dropWhile ((/= ["{"]) . words) (lines src))))}

-- * Blocks

-- | What is between braces, one thing to a line: an entity, or a brush in one. The whole file
-- is one too, on line 0.
data Block = Block
  { line :: Int
  , keys :: [(Text, Text)]
  , faces :: [(Plane, Text)]
  -- ^ Each with its texture.
  , blocks :: [Block]
  }

emptyBlock :: Int -> Block
emptyBlock line = Block{line, keys = [], faces = [], blocks = []}

at :: Int -> Text -> Text
at n msg = "line " <> show n <> ": " <> msg

-- | Reads the rest of a block from the numbered lines, and gives the lines after it.
block :: Block -> [(Int, Text)] -> Either Text (Block, [(Int, Text)])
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

-- | Two quoted strings. TrenchBroom writes a quote in one as \", and a backslash as it is.
keyValue :: Text -> Maybe (Text, Text)
keyValue l = do
  (k, rest) <- quoted l
  (v, end) <- quoted rest
  (k, v) <$ guard (isBlank end)
  where
    quoted = inside <=< T.stripPrefix "\"" . T.stripStart
    inside s = do
      let (before, after) = T.break (== '"') s
      rest <- T.stripPrefix "\"" after
      case T.stripSuffix "\\" before of
        Just start -> first ((start <> "\"") <>) <$> inside rest
        Nothing -> Just (before, rest)

-- | Three points (clockwise from outside) and a texture; alignment is skipped.
face :: Text -> Maybe (Plane, Text)
face l = do
  ("(" : x0 : y0 : z0 : ")" : "(" : x1 : y1 : z1 : ")" : "(" : x2 : y2 : z2 : ")" : texture : _) <- Just (words l)
  p0 <- position [x0, y0, z0]
  p1 <- position [x1, y1, z1]
  p2 <- position [x2, y2, z2]
  let n = cross (p2 - p0) (p1 - p0)
  guard (norm n >= 1e-9)
  Just (Plane (normalize n) (dot (normalize n) p0), texture)

position :: [Text] -> Maybe Vec
position s = do
  [x, y, z] <- traverse number s
  Just (V3 x z (negate y) ^/ 32)

-- | Also reads "-.5" and "1.", and is much faster than 'readText', which is left with exponents.
number :: Text -> Maybe Double
number s
  | Just rest <- T.stripPrefix "-" s = negate <$> number rest
  | T.null digits || not (T.all isDigit digits) = readText s
  -- Doubles hold both of these exactly.
  | value < (2 ^ (53 :: Int) :: Integer) && scale <= (10 ^ (22 :: Int) :: Integer) = Just (value / scale)
  | otherwise = Just (fromRational (value % scale))
  where
    (whole, fraction) = T.drop 1 <$> T.breakOn "." s
    digits = whole <> fraction
    value, scale :: (Num a) => a
    value = T.foldl' (\n d -> 10 * n + fromIntegral (digitToInt d)) 0 digits
    scale = T.foldl' (\n _ -> 10 * n) 1 fraction

-- * The level

toLevel :: [Block] -> Either Text Level
toLevel es = do
  world <- maybeToRight "the first entity must be worldspawn" (find ((== "worldspawn") . textOf "classname") (take 1 es))
  forM_ es $ \e ->
    check e (textOf "classname" e `elem` (["trigger_kill", "checkpoint", "crystal", "orb_refresh", "orb_required"] <> groups)) $
      "unknown entity " <> show (textOf "classname" e) <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"

  level <- about world
  solids <- traverse solid (concatMap (.blocks) (named groups))
  killZones <- map (.poly) <$> traverse solid (concatMap (.blocks) (named ["trigger_kill"]))

  -- A section is a layer with a checkpoint in it, and the order of the layers is the course's.
  placed <- forM (named ["checkpoint"]) $ \e -> do
    layer <- needed e "a checkpoint must be in a layer of its own, not in the default one. Each section is a layer" (layerOf e)
    place <- given layer "_tb_layer_sort_index" (readText @Int)
    pure ((place, layer.line), e)
  let ordered = sortWith fst placed
      sections = map (snd . fst) ordered
  distinct placed $ \other -> "the checkpoint on line " <> show other <> " is in the same layer. Each section needs its own"
  checkpoints <- forM ordered $ \(_, e) -> do
    (centre, radius, lowest) <- extent e
    ga <- given e "ga" $ \s -> if T.toLower s == "unlimited" then Just Unlimited else Uses <$> mfilter (>= 0) (readText s)
    pure (Checkpoint (withY lowest centre) radius (fromMaybe (Uses 1) ga) (textOf "hint" e))
  let sectionOf e = needed e ("this " <> textOf "classname" e <> " must be in a layer with a checkpoint") (layerOf e >>= (`elemIndex` sections) . (.line))

  orbs <- forM (named ["orb_refresh", "orb_required"]) $ \e -> do
    (centre, radius, _) <- extent e
    section <- sectionOf e
    let required = textOf "classname" e == "orb_required"
    check e (not required || section + 1 < length checkpoints) "this orb_required is in the last section, so there is no checkpoint for it to open"
    pure (Orb centre radius (if required then RequiredFor (section + 1) else Refresh) section)
  crystalsBy <- forM (named ["crystal"]) $ \e -> do
    pos <- needed e "this crystal needs an origin" =<< given e "origin" (position . words)
    turn <- Turn <$> sectionOf e <*> (fromMaybe 0 <$> given e "orbs" readText)
    check e (turn.turnOrbs >= 0) "crystal's orbs can't be negative"
    pure (Crystal pos turn, e)
  -- The crystal can't be in two places at once.
  distinct [(c.crystalTurn, e) | (c, e) <- crystalsBy] $ \other ->
    "the crystal on line " <> show other <> " is in the same section with the same orbs, and only one can be active at a time"

  check world (not (null checkpoints)) "the map has no checkpoint"
  let pillars = map (Solid Ground . standOf) checkpoints
      lowest = foldl' min (1 / 0) (map (.cpCentre.y) checkpoints)
  Right level{solids = solids <> pillars, crystals = map fst crystalsBy, checkpoints, orbs, killZones, abyss = lowest - fallDepth}
  where
    groups = ["worldspawn", "func_group", "func_detail"]
    named names = filter ((`elem` names) . textOf "classname") es
    -- TrenchBroom puts the id of its group on an entity, or else that of its layer. The
    -- default layer has none.
    layerOf e = maybe (holder "_tb_layer" e) layerOf (holder "_tb_group" e)
    holder kind e = do
      n <- lookup kind e.keys
      find (\g -> textOf "_tb_type" g == kind && textOf "_tb_id" g == n) es

about :: Block -> Either Text Level
about world = do
  difficulty <- given world "difficulty" $ \s -> find ((== T.toLower s) . T.toLower . difficultyName) every
  Right emptyLevel{levelName = fromMaybe "Untitled" (lookup "name" world.keys), description = textOf "description" world, difficulty}

-- | What there must be, or else an error about a block.
needed :: Block -> Text -> Maybe a -> Either Text a
needed b msg = maybeToRight (at b.line msg)

-- | Checks that no two blocks have the same key. The message is given the line of the first.
distinct :: (Ord k) => [(k, Block)] -> (Int -> Text) -> Either Text ()
distinct keyed msg =
  forM_ (zip sorted (drop 1 sorted)) $ \((k, a), (k', b)) -> check b (k /= k') (msg a.line)
  where
    sorted = sortWith fst keyed

check :: Block -> Bool -> Text -> Either Text ()
check b ok msg = needed b msg (guard ok)

textOf :: Text -> Block -> Text
textOf k = fromMaybe "" . lookup k . (.keys)

-- | An entity's key, unless it is missing or blank.
given :: Block -> Text -> (Text -> Maybe a) -> Either Text (Maybe a)
given e k rd
  | isBlank v = Right Nothing
  | otherwise = Just <$> needed e ("can't read " <> k <> " " <> show v) (rd v)
  where
    v = textOf k e

solid :: Block -> Either Text Solid
solid b = Solid material <$> needed b "this brush doesn't close a solid" (brushPoly (map fst b.faces))
  where
    material = if any (("slippery" `T.isSuffixOf`) . T.toLower . snd) b.faces then Slippery else Ground

-- | The middle of an entity's brushes, half their width across x and z, and their lowest height.
extent :: Block -> Either Text (Vec, Double, Double)
extent e = do
  check e (not (null e.blocks)) ("this " <> textOf "classname" e <> " needs a brush: its size is the size in the game")
  (lo, hi) <- boxOf . concatMap (\s -> [s.poly.polyMin, s.poly.polyMax]) <$> traverse solid e.blocks
  Right (0.5 *^ (lo + hi), (hi.x - lo.x + hi.z - lo.z) / 4, lo.y)
