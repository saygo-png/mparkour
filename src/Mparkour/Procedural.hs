-- | Procedural maps: courses of random sections as the player wants them. Each section is of another
-- kind than the one before ("Mparkour.Section"). One is thrown away when its way allows more than it
-- should, or when a player who steers has an easier one ("Mparkour.Steer").
module Mparkour.Procedural (
  Recipe (..),
  defaultRecipe,
  Tech (..),
  techName,
  marginsOf,
  Kind (..),
  Making (..),
  Stage (..),
  buildMap,
  portionOf,
  sectionsOf,
) where

import Control.Monad.State.Strict (evalStateT)
import Data.List (scanl', sortOn)
import Mparkour.Infinite (Infinite (..), newInfinite, pave)
import Mparkour.Level
import Mparkour.Math
import Mparkour.Reach (Obstacle (..))
import Mparkour.Recipe
import Mparkour.Scenery (splits)
import Mparkour.Section
import Mparkour.Steer
import Mparkour.Ways
import System.Random (mkStdGen, randoms, splitGen)

-- | A map in the making.
data Making = Making
  { soFar :: Infinite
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
    opening = Making{soFar = blank{level = blank.level{levelName = "Procedural map", checkpoints = [startOf (siteAt curve recipe [] 1)], gaCurve = curve}}, made = [], steps = 0}
    blank = newInfinite 0 (mkStdGen 0)

add :: Stage -> Making -> Making
add s m = Making{soFar = pave s.to.cpCentre m.soFar{level = longer}, made = s : m.made, steps = 0}
  where
    l = m.soFar.level
    longer =
      l
        { solids = l.solids ++ map (Solid Ground . (.poly)) (s.platform ++ s.blocks)
        , killZones = l.killZones ++ map (Solid Ground) s.red
        , crystals = l.crystals ++ [Crystal s.crystal (Turn (length l.checkpoints - 1) 0)]
        , checkpoints = l.checkpoints ++ [s.to]
        }

-- | How much of a map is there, up to 1. Nobody knows how many tries a section takes, so within
-- one this only gets closer and closer to all of it. Most take about 200 steps.
portionOf :: Recipe -> Making -> Double
portionOf recipe m = (fromIntegral (length m.made) + tried / (tried + 200)) / fromIntegral recipe.sections
  where
    tried = fromIntegral m.steps

-- | Where the section with a number goes, after those before it.
siteAt :: GaCurve -> Recipe -> [Stage] -> Int -> Site
siteAt curve recipe before n = Site{curve, recipe, h = hardnessIn recipe (lerp recipe.easiest recipe.hardest done), beyond = 1, before = take 4 before}
  where
    done = fromIntegral (n - 1) / fromIntegral (max 1 (recipe.sections - 1))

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
