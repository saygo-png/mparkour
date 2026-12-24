-- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.
-- editor/README.md covers setup; editor/mparkour/mparkour.fgd defines the entities.
--
-- * Brushes of @worldspawn@, @func_group@ and @func_detail@ are solids;
--   'Slippery' if any face has the @slippery@ texture.
-- * @trigger_kill@ brushes are kill zones.
-- * @checkpoint@, @orb_refresh@ and @orb_required@ are brushes sized like
--   their circle or sphere.
-- * @crystal@ is a place for the crystal; its @checkpoint@ and @orbs@ say when
--   it is there.
-- * @worldspawn@'s @name@, @description@ and @difficulty@ are what the map selection shows.
--
-- Map units are 32 to a metre, z up; the map's +y is the game's -z.
-- Quake and Valve 220 faces both work.
module Mparkour.MapFile (
  parseMap,
) where

import Control.Monad (unless, when, zipWithM_)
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

data Tok = Open | Close | ParenL | ParenR | Bracket | Str String | Word String
  deriving stock (Eq, Show)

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
    | c == '{' -> ((n, Open) :) <$> tokens n rest
    | c == '}' -> ((n, Close) :) <$> tokens n rest
    | c == '(' -> ((n, ParenL) :) <$> tokens n rest
    | c == ')' -> ((n, ParenR) :) <$> tokens n rest
    | c `elem` ("[]" :: String) -> ((n, Bracket) :) <$> tokens n rest
    | otherwise ->
        let (w, rest') = break (\x -> isSpace x || x `elem` ("{}()[]\"" :: String)) (c : rest)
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
  (n, Open) : ts -> go (Entity n [] []) ts
  (n, t) : _ -> Left (at n ("expected { to start an entity, found " <> showTok t))
  [] -> Left "the file ends inside an entity"
  where
    go e = \case
      (_, Close) : rest -> Right (e{keys = reverse e.keys, brushes = reverse e.brushes}, rest)
      (_, Str k) : (_, Str v) : rest -> go e{keys = (k, v) : e.keys} rest
      (n, Open) : rest -> do
        (b, rest') <- brush n rest
        go e{brushes = b : e.brushes} rest'
      (n, t) : _ -> Left (at n ("expected a key, a brush or }, found " <> showTok t))
      [] -> Left (at e.entLine "this entity doesn't end")

brush :: Int -> Parser RawBrush
brush n = go []
  where
    go faces = \case
      (_, Close) : rest -> Right (RawBrush n (reverse faces), rest)
      ts@((_, ParenL) : _) -> do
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
    (_, Word tex) : rest -> do
      let n = cross (p2 - p0) (p1 - p0)
      when (norm n < 1e-9) (Left (at n0 "a face's three points are on one line"))
      let nn = normalize n
      Right ((Plane nn (dot nn p0), tex), dropWhile (not . faceEnd . snd) rest)
    (m, t) : _ -> Left (at m ("expected a texture name, found " <> showTok t))
    [] -> Left "the file ends inside a face"
  where
    faceEnd t = t == ParenL || t == Close

point :: Parser Vec
point = \case
  (_, ParenL) : (n, Word x) : (_, Word y) : (_, Word z) : (_, ParenR) : rest ->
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
  Open -> "{"
  Close -> "}"
  ParenL -> "("
  ParenR -> ")"
  Bracket -> "a bracket"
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
  world <- maybe (Left "the first entity must be worldspawn") Right (find ((== Just "worldspawn") . lookup "classname" . (.keys)) (take 1 es))
  difficulty <- optional world "difficulty" Nothing (fmap Just . difficultyNamed)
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
  orbs <-
    sequence
      [ case for of
          Nothing -> Right o
          Just k
            | k >= 2 && k <= count -> Right o{orbKind = RequiredFor (k - 1)}
            | otherwise -> Left (at n ("orb_required's checkpoint must be one of 2 to " <> show count <> ", not " <> show k))
      | OrbPart n for o <- parts
      ]
  crystals <-
    sequence
      [ if
          | k < 1 || k > count -> Left (at n ("crystal's checkpoint must be one of 1 to " <> show count <> ", not " <> show k))
          | picked < 0 -> Left (at n ("crystal's orbs can't be negative, but it is " <> show picked))
          | otherwise -> Right (Crystal pos (Turn (k - 1) picked))
      | CrystalPart n pos (k, picked) <- parts
      ]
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
      , description = fromMaybe "" (lookup "description" world.keys)
      , difficulty
      , solids = concat [s | Solids s <- parts]
      , crystals
      , checkpoints = map (snd . snd) numbered
      , orbs
      , killZones = concat [s | Kills s <- parts]
      , gaCurve = defaultGaCurve
      }

part :: Entity -> Either String Part
part e = case lookup "classname" e.keys of
  Nothing -> Left (at e.entLine "this entity has no classname")
  Just cls
    | cls `elem` ["worldspawn", "func_group", "func_detail"] -> Solids <$> traverse (solidOf materialOf) e.brushes
    | cls == "trigger_kill" -> Kills <$> traverse (solidOf (const Ground)) e.brushes
    | cls == "checkpoint" -> do
        (lo, hi) <- bounds
        k <- required "number" readMaybe
        ga <- optional e "ga" (Uses 1) gaLimit
        let centre = withY lo.y (0.5 *^ (lo + hi))
        Right (CheckpointPart e.entLine k Checkpoint{cpCentre = centre, cpRadius = radiusOf lo hi, cpGa = ga, cpHint = fromMaybe "" (lookup "hint" e.keys)})
    | cls == "crystal" -> do
        pos <- origin
        k <- required "checkpoint" readMaybe
        picked <- optional e "orbs" 0 readMaybe
        Right (CrystalPart e.entLine pos (k, picked))
    | cls == "orb_refresh" -> do
        o <- orb
        Right (OrbPart e.entLine Nothing o)
    | cls == "orb_required" -> do
        o <- orb
        k <- required "checkpoint" readMaybe
        Right (OrbPart e.entLine (Just k) o)
    | otherwise -> Left (at e.entLine ("unknown entity " <> show cls <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"))
  where
    origin = required "origin" (position . words)
    -- Corners of the entity's brushes: place and size.
    bounds = do
      polys <- traverse (fmap (.poly) . solidOf (const Ground)) e.brushes
      case nonEmpty polys of
        Nothing -> Left (at e.entLine ("this " <> fromMaybe "" (lookup "classname" e.keys) <> " needs a brush: its size is the size in the game"))
        Just ps -> Right (foldl1' vmin (fmap (.polyMin) ps), foldl1' vmax (fmap (.polyMax) ps))
    -- Half the brush's width, across x and z.
    radiusOf lo hi = (hi.x - lo.x + hi.z - lo.z) / 4
    orb = do
      (lo, hi) <- bounds
      Right (Orb (0.5 *^ (lo + hi)) (radiusOf lo hi) Refresh)
    required :: String -> (String -> Maybe a) -> Either String a
    required k rd = case lookup k e.keys of
      Nothing -> Left (at e.entLine ("this entity needs a " <> k))
      Just v -> maybe (Left (at e.entLine ("can't read " <> k <> " " <> show v))) Right (rd v)
    gaLimit s
      | map toLower s == "unlimited" = Just Unlimited
      | otherwise = Uses <$> readMaybe s
    materialOf textures = if any ((== "slippery") . baseName) textures then Slippery else Ground
    baseName = map toLower . reverse . takeWhile (/= '/') . reverse

-- | An entity's key, or a default when it is missing or blank.
optional :: Entity -> String -> a -> (String -> Maybe a) -> Either String a
optional e k def rd = case lookup k e.keys of
  Nothing -> Right def
  Just v | all isSpace v -> Right def
  Just v -> maybe (Left (at e.entLine ("can't read " <> k <> " " <> show v))) Right (rd v)

difficultyNamed :: String -> Maybe Difficulty
difficultyNamed s = find ((== map toLower s) . map toLower . difficultyName) [minBound ..]

solidOf :: ([String] -> Material) -> RawBrush -> Either String Solid
solidOf material (RawBrush n faces) = case brushPoly (map fst faces) of
  Just poly -> Right Solid{material = material (map snd faces), poly}
  Nothing -> Left (at n "this brush doesn't close a solid")
