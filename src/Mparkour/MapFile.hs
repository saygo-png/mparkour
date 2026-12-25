-- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.
-- editor/README.md says what the entities and textures mean.
--
-- Map units are 32 to a metre, z up; the map's +y is the game's -z.
-- Quake and Valve 220 faces both work.
module Mparkour.MapFile (
  parseMap,
) where

import Control.Monad (forM, unless, when, zipWithM_)
import Data.Char (isSpace, toLower)
import Data.Foldable1 (foldl1')
import Data.List (find, isSuffixOf, sortOn)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe, listToMaybe)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Text.Read (readMaybe)

unitsPerMetre :: Double
unitsPerMetre = 32

-- | Reads a map, or says what is wrong and on which line.
parseMap :: String -> Either String Level
parseMap src = toLevel =<< entities =<< tokens 1 src

-- * Tokens

-- | A quoted string, or a word or one of the 'symbols'.
data Tok = Str String | Word String
  deriving stock (Eq, Show)

symbols :: String
symbols = "{}()[]"

tokens :: Int -> String -> Either String [(Int, Tok)]
tokens n = \case
  [] -> Right []
  '\n' : rest -> tokens (n + 1) rest
  '/' : '/' : rest -> tokens n (dropWhile (/= '\n') rest)
  '"' : rest -> case quoted rest of
    Just (s, lines', rest') -> ((n, Str s) :) <$> tokens (n + lines') rest'
    Nothing -> Left (at n "a quoted string doesn't end")
  c : rest
    | isSpace c -> tokens n rest
    | c `elem` symbols -> ((n, Word [c]) :) <$> tokens n rest
    | otherwise ->
        let (w, rest') = break (\x -> isSpace x || x `elem` '"' : symbols) (c : rest)
         in ((n, Word w) :) <$> tokens n rest'
  where
    quoted = go "" 0
      where
        go acc k = \case
          '\\' : '"' : s -> go ('"' : acc) k s
          '"' : s -> Just (reverse acc, k, s)
          '\n' : s -> go ('\n' : acc) (k + 1) s
          c : s -> go (c : acc) k s
          [] -> Nothing

at :: Int -> String -> String
at n msg = "line " <> show n <> ": " <> msg

-- * Entities

data Entity = Entity
  { entLine :: Int
  , keys :: [(String, String)]
  , brushes :: [RawBrush]
  }

data RawBrush = RawBrush Int [(Plane, String)]

type Parser a = [(Int, Tok)] -> Either String (a, [(Int, Tok)])

entities :: [(Int, Tok)] -> Either String [Entity]
entities = \case
  [] -> Right []
  ts -> do
    (e, rest) <- entity ts
    (e :) <$> entities rest

entity :: Parser Entity
entity = \case
  (n, Word "{") : ts -> go (Entity n [] []) ts
  (n, t) : _ -> Left (at n ("expected { to start an entity, found " <> showTok t))
  [] -> Left "the file ends inside an entity"
  where
    go e = \case
      (_, Word "}") : rest -> Right (e{keys = reverse e.keys, brushes = reverse e.brushes}, rest)
      (_, Str k) : (_, Str v) : rest -> go e{keys = (k, v) : e.keys} rest
      (n, Word "{") : rest -> do
        (b, rest') <- brush n rest
        go e{brushes = b : e.brushes} rest'
      (n, t) : _ -> Left (at n ("expected a key, a brush or }, found " <> showTok t))
      [] -> Left (at e.entLine "this entity doesn't end")

brush :: Int -> Parser RawBrush
brush n = go []
  where
    go faces = \case
      (_, Word "}") : rest -> Right (RawBrush n (reverse faces), rest)
      ts@((_, Word "(") : _) -> do
        (f, rest) <- face ts
        go (f : faces) rest
      (m, Word w) : _
        | w `elem` ["brushDef", "brushDef3", "patchDef2", "patchDef3"] -> Left (at m (w <> " isn't supported: save the map in the Quake or Valve 220 format"))
      (m, t) : _ -> Left (at m ("expected a face or }, found " <> showTok t))
      [] -> Left (at n "this brush doesn't end")

-- | A face: three points (clockwise from outside) and a texture; alignment is skipped.
face :: Parser (Plane, String)
face ts0 = do
  let n0 = maybe 0 fst (listToMaybe ts0)
  (p0, ts1) <- point ts0
  (p1, ts2) <- point ts1
  (p2, ts3) <- point ts2
  case ts3 of
    (_, Word tex) : rest | tex `notElem` map (: []) symbols -> do
      let n = cross (p2 - p0) (p1 - p0)
      when (norm n < 1e-9) (Left (at n0 "a face's three points are on one line"))
      let nn = normalize n
      Right ((Plane nn (dot nn p0), tex), dropWhile (not . faceEnd . snd) rest)
    (m, t) : _ -> Left (at m ("expected a texture name, found " <> showTok t))
    [] -> Left "the file ends inside a face"
  where
    faceEnd = (`elem` [Word "(", Word "}"])

point :: Parser Vec
point = \case
  (_, Word "(") : (n, Word x) : (_, Word y) : (_, Word z) : (_, Word ")") : rest ->
    maybe (Left (at n "expected three numbers in a point")) (Right . (,rest)) (position [x, y, z])
  (n, t) : _ -> Left (at n ("expected a point ( x y z ), found " <> showTok t))
  [] -> Left "the file ends inside a face"

readNumber :: String -> Maybe Double
readNumber s = readMaybe (fixup s)
  where
    -- 'read' rejects "-.5" and "1.".
    fixup = \case
      '-' : rest -> '-' : fixup rest
      '.' : rest -> fixup ('0' : '.' : rest)
      x
        | "." `isSuffixOf` x -> x <> "0"
        | otherwise -> x

position :: [String] -> Maybe Vec
position s = do
  [x, y, z] <- traverse readNumber s
  pure (V3 x z (negate y) ^/ unitsPerMetre)

showTok :: Tok -> String
showTok = \case
  Str s -> show s
  Word w -> w

-- * The level

data Part
  = Solids [Solid]
  | Kills [Solid]
  | CheckpointPart Int Int Checkpoint
  | -- | A crystal place's line, position, and checkpoint number (1 is the
    --     first) and refresh orbs.
    CrystalPart Int Vec (Int, Int)
  | -- | An orb; a required orb carries its checkpoint number (1 is the first).
    OrbPart Int (Maybe Int) Orb

toLevel :: [Entity] -> Either String Level
toLevel es = do
  world <- maybe (Left "the first entity must be worldspawn") Right (find ((== "worldspawn") . textOf "classname") (take 1 es))
  difficulty <- optional world "difficulty" difficultyNamed
  parts <- traverse part es
  let numbered = sortOn fst [(k, (n, c)) | CheckpointPart n k c <- parts]
  when (null numbered) (Left "the map has no checkpoint")
  zipWithM_
    ( \i (k, (n, _)) ->
        unless (k == i) (Left (at n ("checkpoints must be numbered 1, 2, 3 and so on without gaps or repeats, but this one is " <> show k <> " where " <> show i <> " was expected")))
    )
    [1 ..]
    numbered
  let count = length numbered
      checkpointFrom lowest n what k
        | k >= lowest && k <= count = Right (k - 1)
        | otherwise = Left (at n (what <> "'s checkpoint must be one of " <> show lowest <> " to " <> show count <> ", not " <> show k))
  orbs <- sequence [maybe (Right o) (fmap (\k -> o{orbKind = RequiredFor k}) . checkpointFrom 2 n "orb_required") for | OrbPart n for o <- parts]
  crystals <- forM [(n, pos, w) | CrystalPart n pos w <- parts] $ \(n, pos, (k, picked)) -> do
    checkpoint <- checkpointFrom (1 :: Int) n "crystal" k
    when (picked < 0) (Left (at n ("crystal's orbs can't be negative, but it is " <> show picked)))
    pure (Crystal pos (Turn checkpoint picked))
  -- The crystal can't be in two places at once.
  let turns = sortOn fst [(w, n) | CrystalPart n _ w <- parts]
  zipWithM_
    ( \(w, n) (w', n') ->
        when (w == w') (Left (at (max n n') ("another crystal, on line " <> show (min n n') <> ", has the same checkpoint and orbs (" <> show (fst w) <> " and " <> show (snd w) <> "), and only one can be active at a time")))
    )
    turns
    (drop 1 turns)
  Right
    Level
      { levelName = fromMaybe "Untitled" (lookup "name" world.keys)
      , description = textOf "description" world
      , difficulty
      , solids = concat [s | Solids s <- parts]
      , crystals
      , checkpoints = map (snd . snd) numbered
      , orbs
      , killZones = concat [s | Kills s <- parts]
      , gaCurve = defaultGaCurve
      }

part :: Entity -> Either String Part
part e = case textOf "classname" e of
  "" -> Left (at e.entLine "this entity has no classname")
  "trigger_kill" -> Kills <$> traverse (solidOf (const Ground)) e.brushes
  "checkpoint" -> do
    (lo, hi) <- bounds
    k <- required "number" readMaybe
    ga <- optional e "ga" gaLimit
    Right (CheckpointPart e.entLine k (Checkpoint (withY lo.y (0.5 *^ (lo + hi))) (radiusOf lo hi) (fromMaybe (Uses 1) ga) (textOf "hint" e)))
  "crystal" -> do
    pos <- required "origin" (position . words)
    k <- required "checkpoint" readMaybe
    picked <- optional e "orbs" readMaybe
    Right (CrystalPart e.entLine pos (k, fromMaybe 0 picked))
  "orb_refresh" -> OrbPart e.entLine Nothing <$> orb
  "orb_required" -> OrbPart e.entLine . Just <$> required "checkpoint" readMaybe <*> orb
  cls
    | cls `elem` ["worldspawn", "func_group", "func_detail"] -> Solids <$> traverse (solidOf materialOf) e.brushes
    | otherwise -> Left (at e.entLine ("unknown entity " <> show cls <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"))
  where
    -- Corners of the entity's brushes: place and size.
    bounds = do
      polys <- traverse (fmap (.poly) . solidOf (const Ground)) e.brushes
      case nonEmpty polys of
        Nothing -> Left (at e.entLine ("this " <> textOf "classname" e <> " needs a brush: its size is the size in the game"))
        Just ps -> Right (foldl1' vmin (fmap (.polyMin) ps), foldl1' vmax (fmap (.polyMax) ps))
    -- Half the brush's width, across x and z.
    radiusOf lo hi = (hi.x - lo.x + hi.z - lo.z) / 4
    orb = do
      (lo, hi) <- bounds
      Right (Orb (0.5 *^ (lo + hi)) (radiusOf lo hi) Refresh)
    required :: String -> (String -> Maybe a) -> Either String a
    required k rd = maybe (Left (at e.entLine ("this entity needs a " <> k))) Right =<< optional e k rd
    gaLimit s
      | map toLower s == "unlimited" = Just Unlimited
      | otherwise = Uses <$> readMaybe s
    materialOf textures = if any ((== "slippery") . baseName) textures then Slippery else Ground
    baseName = map toLower . reverse . takeWhile (/= '/') . reverse

textOf :: String -> Entity -> String
textOf k e = fromMaybe "" (lookup k e.keys)

-- | An entity's key, unless it is missing or blank.
optional :: Entity -> String -> (String -> Maybe a) -> Either String (Maybe a)
optional e k rd
  | all isSpace v = Right Nothing
  | otherwise = maybe (Left (at e.entLine ("can't read " <> k <> " " <> show v))) (Right . Just) (rd v)
  where
    v = textOf k e

difficultyNamed :: String -> Maybe Difficulty
difficultyNamed s = find ((== map toLower s) . map toLower . difficultyName) [minBound ..]

solidOf :: ([String] -> Material) -> RawBrush -> Either String Solid
solidOf material (RawBrush n faces) = case brushPoly (map fst faces) of
  Just poly -> Right Solid{material = material (map snd faces), poly}
  Nothing -> Left (at n "this brush doesn't close a solid")
