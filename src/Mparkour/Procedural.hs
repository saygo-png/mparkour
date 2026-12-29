-- | Procedural maps: courses of random sections as the player wants them. Each section is of another
-- kind than the one before ("Mparkour.Section"). One is thrown away when its way allows more than it
-- should, or when a player who steers has an easier one ("Mparkour.Steer").
module Mparkour.Procedural (module Mparkour.Recipe, module Mparkour.Procedural, Kind (..), Stage (..)) where

import Control.Monad.State.Strict (evalStateT)
import Data.List (scanl')
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Recipe
import Mparkour.Scenery (splits)
import Mparkour.Section
import Mparkour.Steer
import Mparkour.Track
import Mparkour.Ways
import System.Random (mkStdGen, randoms, splitGen)

-- | A map in the making.
data Making = Making
  { plan :: Recipe
  , soFar :: Track
  -- ^ Its level so far, and the ground.
  , made :: [Stage]
  -- ^ Its sections, newest first.
  , steps :: Int
  -- ^ The steps of work since the last one.
  }

-- | The map of a recipe: what there is of it after each step of work, and in the end all of it.
buildMap :: GaCurve -> Recipe -> [Making]
buildMap curve recipe = scanl' (\m -> maybe m{steps = m.steps + 1} (`add` m)) opening (sectionsOf curve recipe)
  where
    opening = Making{plan = recipe, soFar = begun (startOf (siteAt curve recipe [] 1)) emptyLevel{levelName = "Procedural map", gaCurve = curve}, made = [], steps = 0}
    add s m = m{soFar = extended (s.platform ++ s.blocks) s.red s.crystal s.to m.soFar, made = s : m.made, steps = 0}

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
siteAt :: GaCurve -> Recipe -> [Stage] -> Int -> Site
siteAt curve recipe before n = Site{curve, recipe, h = hardnessIn recipe (lerp recipe.easiest recipe.hardest done), beyond = 1, before = take 4 before}
  where
    done
      | endless recipe = 1 - exp (-(fromIntegral (n - 1) / 15))
      | otherwise = fromIntegral (n - 1) / fromIntegral (max 1 (recipe.sections - 1))

-- | The sections of a map, with a 'Nothing' for each step of work before each.
sectionsOf :: GaCurve -> Recipe -> [Maybe Stage]
sectionsOf curve recipe = go gen [] 1
  where
    (shuffle, gen) = splitGen (mkStdGen recipe.mapNumber)
    -- The kinds are dealt like cards. A map has a tight roof only now and then.
    deck = again $ map snd (sortOn fst (zip (randoms shuffle :: [Double]) [Open, Open, Open, Fence, Ledge, Tower, Roof]))
    again kinds = kinds <> again kinds
    go gen' before n
      | n > recipe.sections = []
      | otherwise = untilOne (concat (zipWith3 tried rooms (concatMap (replicate patient) (zip kinds themes)) (splits tries)))
      where
        untilOne = \case
          Just s : _ -> Just s : go later (s : before) (n + 1)
          Nothing : more -> Nothing : untilOne more
          [] -> []
        (now, later) = splitGen gen'
        (looks, tries) = splitGen now
        site = siteAt curve recipe before n
        -- Sections in a row are of different kinds, if they can be. After many tries it is the next one's turn.
        kinds = concatMap (replicate 8) . again $ case filter (`notElem` map (.kind) (take 1 before)) fitting of
          [] -> take 1 fitting
          others -> others
        fitting = kindsAt site (take 7 (drop n deck))
        themes = splits looks
        -- Some recipes leave an easier way nearly everywhere, so it asks for less in time.
        rooms = concat [replicate patience (tooFar e site.h, launchesFor Room{window = round (e * steady site.h), aim = max (2 * pi / 180) (aimAt site.h)}) | e <- iterate (* 1.15) 1]
        patience = 3 + round (min 1 recipe.obstacles * harder 35 375 2000 site.h) :: Int
        tried (beyond, launches) (kind, theme) try = case evalStateT (themeOf site kind) theme of
          Nothing -> [Nothing]
          Just drawn -> concatMap ((Nothing :) . maybe [] (checked launches)) (sectionsAt site{beyond} kind drawn try)
    checked launches b
      | launches.room.window > 34 = [Just b.stage]
      | otherwise = map (const Nothing) hard ++ [Just b.stage | null easy]
      where
        (hard, easy) = break id (easily b.stage.route.way launches b.alone b.near b.stage.crystal)

-- | For how many tries a section keeps its theme.
patient :: Int
patient = 10
