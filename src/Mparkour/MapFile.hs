-- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.
-- editor/README.md says what the entities and textures mean.
--
-- Map units are 32 to a metre, z up; the map's +y is the game's -z.
-- Quake and Valve 220 faces both work.
module Mparkour.MapFile (parseMap) where

import Control.Monad (forM, forM_, guard)
import Data.Char (isSpace, toLower)
import Data.List (find, isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Text.Read (readMaybe)

-- | Reads a map, or says what is wrong and on which line.
parseMap :: String -> Either String Level
parseMap src = do
  (file, _) <- block (emptyBlock 0) numbered
  toLevel file.blocks
  where
    numbered = filter (not . skipped . snd) (zip [1 ..] (lines src))
    skipped l = all isSpace l || "//" `isPrefixOf` l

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
    | Just k <- keyValue l -> block b{keys = b.keys ++ [k]} rest
    | Just f <- face l -> block b{faces = b.faces ++ [f]} rest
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
  [x, y, z] <- traverse (readMaybe . fixup) s
  Just (V3 x z (negate y) ^/ 32)
  where
    -- 'read' rejects "-.5" and "1.".
    fixup = \case
      '-' : rest -> '-' : fixup rest
      x -> ['0' | "." `isPrefixOf` x] <> x <> ['0' | "." `isSuffixOf` x]

-- * The level

toLevel :: [Block] -> Either String Level
toLevel es = do
  world <- maybe (Left "the first entity must be worldspawn") Right (find ((== "worldspawn") . textOf "classname") (take 1 es))
  forM_ es $ \e ->
    check e (textOf "classname" e `elem` ["trigger_kill", "checkpoint", "crystal", "orb_refresh", "orb_required"] ++ groups) $
      "unknown entity " <> show (textOf "classname" e) <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"

  difficulty <- optional world "difficulty" $ \s -> find ((== map toLower s) . map toLower . difficultyName) [minBound ..]
  solids <- traverse solid (concatMap (.blocks) (named groups))
  killZones <- traverse solid (concatMap (.blocks) (named ["trigger_kill"]))

  numbered <- sortOn fst <$> forM (named ["checkpoint"]) (\e -> (,e) <$> required e "number" readMaybe)
  forM_ (zip [1 :: Int ..] numbered) $ \(i, (k, e)) ->
    check e (k == i) $
      "checkpoints must be numbered 1, 2, 3 and so on without gaps or repeats, but this one is " <> show k <> " where " <> show i <> " was expected"
  checkpoints <- forM numbered $ \(_, e) -> do
    (centre, radius, lowest) <- extent e
    ga <- optional e "ga" $ \s -> if map toLower s == "unlimited" then Just Unlimited else Uses <$> readMaybe s
    pure (Checkpoint (withY lowest centre) radius (fromMaybe (Uses 1) ga) (textOf "hint" e))
  let checkpointFrom first e = required e "checkpoint" readMaybe >>= among first e
      among first e k = do
        check e (k >= first && k <= length checkpoints) $
          textOf "classname" e <> "'s checkpoint must be one of " <> show first <> " to " <> show (length checkpoints) <> ", not " <> show k
        pure (k - 1)

  orbs <- forM (named ["orb_refresh", "orb_required"]) $ \e -> do
    (centre, radius, _) <- extent e
    if textOf "classname" e == "orb_refresh"
      then Orb centre radius Refresh <$> (among 1 e . fromMaybe 1 =<< optional e "checkpoint" readMaybe)
      else (\opened -> Orb centre radius (RequiredFor opened) (opened - 1)) <$> checkpointFrom 2 e
  crystals <- forM (named ["crystal"]) $ \e -> do
    pos <- required e "origin" (position . words)
    turn <- Turn <$> checkpointFrom 1 e <*> (fromMaybe 0 <$> optional e "orbs" readMaybe)
    check e (turn.turnOrbs >= 0) "crystal's orbs can't be negative"
    pure (e, Crystal pos turn)
  -- The crystal can't be in two places at once.
  let turns = sortOn ((.crystalTurn) . snd) crystals
  forM_ (zip turns (drop 1 turns)) $ \((a, c), (b, c')) ->
    check b (c.crystalTurn /= c'.crystalTurn) $
      "the crystal on line " <> show a.line <> " has the same checkpoint and orbs, and only one can be active at a time"

  check world (not (null checkpoints)) "the map has no checkpoint"
  Right
    Level
      { levelName = fromMaybe "Untitled" (lookup "name" world.keys)
      , description = textOf "description" world
      , difficulty
      , solids
      , crystals = map snd crystals
      , checkpoints
      , orbs
      , killZones
      , gaCurve = defaultGaCurve
      }
  where
    groups = ["worldspawn", "func_group", "func_detail"]
    named names = filter ((`elem` names) . textOf "classname") es

check :: Block -> Bool -> String -> Either String ()
check b ok msg = if ok then Right () else Left (at b.line msg)

textOf :: String -> Block -> String
textOf k = fromMaybe "" . lookup k . (.keys)

-- | An entity's key, unless it is missing or blank.
optional :: Block -> String -> (String -> Maybe a) -> Either String (Maybe a)
optional e k rd
  | all isSpace v = Right Nothing
  | otherwise = maybe (Left (at e.line ("can't read " <> k <> " " <> show v))) (Right . Just) (rd v)
  where
    v = textOf k e

required :: Block -> String -> (String -> Maybe a) -> Either String a
required e k rd = maybe (Left (at e.line ("this entity needs a " <> k))) Right =<< optional e k rd

solid :: Block -> Either String Solid
solid b = maybe (Left (at b.line "this brush doesn't close a solid")) (Right . Solid material) (brushPoly (map fst b.faces))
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
