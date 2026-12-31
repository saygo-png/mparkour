-- | Procedural maps: courses of random sections as the player wants them. Each section needs other techs than those
-- before ("Mparkour.Section").
module Mparkour.Procedural (module Mparkour.Recipe, module Mparkour.Procedural, Trick (..), Opening (..), Exit (..), Stage (..)) where

import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Recipe
import Mparkour.Scenery (splits)
import Mparkour.Section
import Mparkour.Track
import System.Random (mkStdGen, randoms, splitGen)

-- | A map in the making.
data Making = Making
  { plan :: Recipe
  , soFar :: Track
  -- ^ Its level so far, and the ground.
  , made :: [Stage]
  -- ^ Its sections, newest first.
  , tries :: [Int]
  -- ^ The number of the try that worked for each section, as far as known: also for sections that aren't made yet.
  , steps :: Int
  -- ^ The steps of work since the last one.
  }

-- | The map of a recipe: what there is of it after each step of work, and in the end all of it. Nearly all of the work
-- is in tries that fail, so with the numbers of those that work the map is there fast.
buildMap :: Recipe -> [Int] -> [Making]
buildMap recipe known = scanl' (\m -> maybe m{steps = m.steps + 1} (`add` m)) opening (sectionsOf recipe known)
  where
    opening = Making{plan = recipe, soFar = begun (startOf (siteAt recipe [] 1)) named, made = [], tries = known, steps = 0}
    named = emptyLevel{levelName = "Procedural map " <> show recipe.mapNumber}
    add (try, s) m = m{soFar = extended (s.platform ++ s.blocks) s.red s.crystal s.orbs s.to m.soFar, made = s : m.made, tries, steps = 0}
      where
        tries = m.tries <> [try | length m.made >= length m.tries]

-- | An infinite course is made so many sections ahead of the players.
lead :: Int
lead = 20

-- | Whether a map can be played: all of it is there, or without an end so much that the rest is in the fog.
playable :: Making -> Bool
playable m = partOf m >= 1

partOf :: Making -> Double
partOf m
  | endless m.plan = norm (maybe 0 (.to.cpCentre) (listToMaybe m.made)) / (fogFar + 30)
  | otherwise = fromIntegral (length m.made) / fromIntegral m.plan.sections

-- | How much of a map is there until it is ready, up to 1. Nobody knows how many tries a section takes, so within
-- one this only gets closer and closer to all of it. Most take about 200 steps.
portionOf :: Making -> Double
portionOf m = min 1 (partOf m + tried / (tried + 200) / fromIntegral (if endless m.plan then 7 else m.plan.sections))
  where
    tried = fromIntegral m.steps

-- | Where the section with a number goes, after those before it.
siteAt :: Recipe -> [Stage] -> Int -> Site
siteAt recipe before n = Site{recipe, h = hardnessIn recipe (lerp recipe.easiest recipe.hardest done), eased = 1, before = take 4 before}
  where
    done
      | endless recipe = 1 - exp (-(fromIntegral (n - 1) / 15))
      | otherwise = fromIntegral (n - 1) / fromIntegral (max 1 (recipe.sections - 1))

-- | The sections of a map, each with the number of its try, and a 'Nothing' for each step of work before it. The search
-- for a section starts at its try in the list.
sectionsOf :: Recipe -> [Int] -> [Maybe (Int, Stage)]
sectionsOf recipe = go (mkStdGen recipe.mapNumber) [] 1
  where
    go gen before n known
      | n > recipe.sections = []
      | otherwise = untilOne (concatMap checked (drop (fromMaybe 0 (listToMaybe known)) (zip [0 ..] (concat (zipWith tries [1 ..] (splits now))))))
      where
        untilOne = \case
          Just s : _ -> Just s : go later (snd s : before) (n + 1) (drop 1 known)
          Nothing : more -> Nothing : untilOne more
          [] -> []
        checked (try, made) = case made of
          Nothing -> [Nothing]
          -- A try that is known to work has no easier ways.
          Just (stage, easier) -> let (hard, easy) = if null known then break id easier else ([], []) in map (const Nothing) hard ++ [Just (try, stage) | null easy]
        (now, later) = splitGen gen
        site = siteAt recipe before n
        -- Those come first that are the least like the sections before.
        tricks = sortOn (likeness before) (map snd (sortWith fst (zip (randoms later :: [Double]) (tricksAt site))))
        -- Each round tries all tricks. Some recipes leave little that works, so then more time for a launch is fine.
        tries turn gen' = zipWith (evalStateT . sectionAt site{eased = 1.1 ^ (turn `div` 4 :: Int)}) (concatMap (replicate patient) tricks) (splits gen')

-- | How much a trick has in common with those of the sections before, the last ones above all.
likeness :: [Stage] -> Trick -> Double
likeness before trick = sum [0.7 ** n * shared old.trick | (n, old) <- zip [0 .. 12] before]
  where
    shared old = sum ([2 | old.exit == trick.exit] <> [2 | old.opening == trick.opening] <> [1 | old.bhops == trick.bhops] <> [5 | old == trick])

-- | For how many tries in a row a section has the same trick.
patient :: Int
patient = 15
