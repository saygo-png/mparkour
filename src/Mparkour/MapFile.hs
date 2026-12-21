{- | Courses made in TrenchBroom: reads a Quake @.map@ file into a 'Level'.

A map is a list of entities, each with key/value pairs and, for some, brushes
(convex solids given by their planes). editor/README.md says how to set up
TrenchBroom; editor/mparkour.fgd defines the entities:

* Brushes of @worldspawn@ (and of @func_group@ and @func_detail@, which
  TrenchBroom uses for groups and layers) are the course's solids. A brush
  is 'Slippery' if any of its faces has the @slippery@ texture, otherwise
  'Ground'.
* Brushes of @trigger_kill@ are kill zones.
* @checkpoint@ (keys @number@, @radius@, @ga@, @hint@), @crystal@, @orb_refresh@
  (@radius@) and @orb_required@ (@radius@, @checkpoint@) are points.
* @worldspawn@'s @name@ is the course's name.

Map units are Quake's, 32 to a metre, with z up; the game's y is up and the
map's +y is the game's -z, so a course built going north runs along -z.

Both the standard Quake face format and Valve 220 are read: only the three
points and the texture name of a face matter.
-}
module Mparkour.MapFile (
  parseMap,
  unitsPerMetre,
) where

import Control.Monad (unless, when, zipWithM_)
import Data.Char (isSpace, toLower)
import Data.List (find, isSuffixOf, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Text.Read (readMaybe)

-- | Map units in a metre.
unitsPerMetre :: Double
unitsPerMetre = 32

-- | Reads a map, or says what is wrong with it and on which line.
parseMap :: String -> Either String Level
parseMap src = toLevel =<< entities =<< tokens 1 src

-- * Tokens

data Tok = Open | Close | ParenL | ParenR | Bracket | Str String | Word String
  deriving stock (Eq, Show)

-- | Each token with its line number.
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
    -- A string's text, how many line breaks it holds, and what follows it.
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

-- | A brush as written: its line and its faces' planes and textures.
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

{- | A face: three points on its plane, clockwise seen from outside (as
TrenchBroom writes them), the texture, then texture alignment, which is
skipped up to the next face.
-}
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

-- | A point, in the game's coordinates.
point :: Parser Vec
point = \case
  (_, ParenL) : (n, Word x) : (_, Word y) : (_, Word z) : (_, ParenR) : rest ->
    maybe (Left (at n "expected three numbers in a point")) (Right . (,rest)) (position [x, y, z])
  (n, t) : _ -> Left (at n ("expected a point ( x y z ), found " <> showTok t))
  [] -> Left "the file ends inside a face"

readNumber :: String -> Maybe Double
readNumber s = readMaybe (fixup s)
  where
    -- Haskell's read wants a digit around the point: "-.5" and "1." aren't numbers to it.
    fixup = \case
      '-' : rest -> '-' : fixup rest
      '.' : rest -> fixup ('0' : '.' : rest)
      x
        | "." `isSuffixOf` x -> x <> "0"
        | otherwise -> x

-- | A point in map units, x y z, in the game's coordinates.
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

-- | What one entity adds to the level.
data Part
  = Solids [Solid]
  | Kills [Solid]
  | CheckpointPart Int Int Checkpoint
  | CrystalPart Crystal
  | {- | An orb, and for a required orb the checkpoint number it is for
    (1 is the first).
    -}
    OrbPart Int (Maybe Int) Orb

toLevel :: [Entity] -> Either String Level
toLevel es = do
  world <- maybe (Left "the first entity must be worldspawn") Right (find ((== Just "worldspawn") . lookup "classname" . (.keys)) (take 1 es))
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
  Right
    Level
      { levelName = fromMaybe "Untitled" (lookup "name" world.keys)
      , solids = concat [s | Solids s <- parts]
      , crystals = [c | CrystalPart c <- parts]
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
        o <- origin
        k <- required "number" readMaybe
        radius <- optional "radius" 2.8 readNumber
        ga <- optional "ga" (Uses 1) gaLimit
        Right (CheckpointPart e.entLine k Checkpoint{cpCentre = o, cpRadius = radius, cpGa = ga, cpHint = fromMaybe "" (lookup "hint" e.keys)})
    | cls == "crystal" -> CrystalPart . Crystal <$> origin
    | cls == "orb_refresh" -> do
        o <- origin
        r <- optional "radius" 1.2 readNumber
        Right (OrbPart e.entLine Nothing (Orb o r Refresh))
    | cls == "orb_required" -> do
        o <- origin
        r <- optional "radius" 1.5 readNumber
        k <- required "checkpoint" readMaybe
        Right (OrbPart e.entLine (Just k) (Orb o r Refresh))
    | otherwise -> Left (at e.entLine ("unknown entity " <> show cls <> " (editor/mparkour/mparkour.fgd lists the ones the game knows)"))
  where
    origin = required "origin" (position . words)
    required :: String -> (String -> Maybe a) -> Either String a
    required k rd = case lookup k e.keys of
      Nothing -> Left (at e.entLine ("this entity needs a " <> k))
      Just v -> maybe (Left (at e.entLine ("can't read " <> k <> " " <> show v))) Right (rd v)
    optional :: String -> a -> (String -> Maybe a) -> Either String a
    optional k def rd = case lookup k e.keys of
      Nothing -> Right def
      Just v | all isSpace v -> Right def
      Just v -> maybe (Left (at e.entLine ("can't read " <> k <> " " <> show v))) Right (rd v)
    gaLimit s
      | map toLower s == "unlimited" = Just Unlimited
      | otherwise = Uses <$> readMaybe s
    materialOf textures = if any ((== "slippery") . baseName) textures then Slippery else Ground
    baseName = map toLower . reverse . takeWhile (/= '/') . reverse

solidOf :: ([String] -> Material) -> RawBrush -> Either String Solid
solidOf material (RawBrush n faces) = case brushPoly planes of
  Just poly -> Right Solid{shape = Brush planes, material = material (map snd faces), poly}
  Nothing -> Left (at n "this brush doesn't close a solid")
  where
    planes = map fst faces
