-- | Random obstacles for procedural sections, around the flights that get through.
module Mparkour.Scenery (Draw, within, oneOf, splits, Look (..), gate, touches) where

import Control.Monad.State.Strict (StateT, state)
import Data.Functor ((<&>))
import Data.List (unfoldr)
import Data.Maybe (catMaybes)
import Mparkour.Clearance (Block (..))
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Infinite (column, cuboid, pick)
import Mparkour.Math
import Mparkour.Reach (Obstacle (..), margin)
import Mparkour.Recipe
import Mparkour.Sim
import System.Random (StdGen, randomR, splitGen)

-- | Something random that may not work out.
type Draw = StateT StdGen Maybe

within :: Double -> Double -> Draw Double
within a b = lerp a b <$> state (randomR (0, 1))

oneOf :: a -> [a] -> Draw a
oneOf x xs = (\r -> pick r x xs) <$> within 0 1

-- | As many independent generators as needed.
splits :: StdGen -> [StdGen]
splits = unfoldr (Just . splitGen)

-- | What a section's obstacles look like.
data Look
  = -- | Broad walls.
    Walls
  | -- | Thick towers of any number of sides, up from the ground or hanging down.
    Towers
  | -- | Walls that are swept back or forward, like a V.
    Wings
  | -- | Deep blocks to skim over or fly along.
    Blocks
  | -- | Thin posts and beams.
    Beams
  deriving stock (Show, Eq)

data Side = OnLeft | OnRight | Above | Below

-- | What stands around one place of a flight, in the way of everything but these flights. It is on some
-- sides of them, more or less close. Nothing hangs over the player when the sky should stay open.
gate :: Double -> Bool -> Look -> [[Vec]] -> PlayerState -> Draw [Poly]
gate h open style flights p = do
  sides <- oneOf [OnLeft] (beside' <> if open then [] else [[Above], [Below, Above]])
  -- Straight across the flight, or at an angle to it.
  turned <- oneOf 0 . pure =<< within (-0.8) 0.8
  size <- within 0 1
  corners <- oneOf 6 [4, 5, 8, 12]
  sweep <- oneOf 0.7 [-0.7]
  deep <- case style of
    Blocks -> within 1 (harder 4 3 2 h)
    Beams -> pure 0.3
    _broad -> within 0.3 (harder 1 1 0.4 h)
  -- The sides aren't all at the same place along the flight.
  apart <- within (-0.5) 0.5 <&> (* harder 6 3 2 h)
  higher <- within 1 6
  let spare = (+ (roomAt h + 0.01)) <$> within 0 (harder 2.5 0.6 0 h)
      facing = atan2 (-p.vel.x) (-p.vel.z) + turned
      right = V3 (cos facing) 0 (-(sin facing))
      wide = lerp 5 (harder 8 12 16 h) size / 2
      round' = lerp 1 (harder 2.5 3.5 5 h) size
      tall = harder 3 7 12 h
      reach = if style == Towers then round' else deep
      part room = \case
        OnLeft -> beside room (-1) apart
        OnRight -> beside room 1 (-apart)
        Below
          | low < 0.5 -> []
          | style == Towers -> [column corners facing round' 0 (spot apart 0 low) low]
          | otherwise -> [slab apart 0 0 (2 * wide) (if style == Beams then low - 0.5 else 0) low]
          where
            low = (fst (around apart reach)).y - room
        Above
          | style == Towers -> [column corners facing round' 0 (spot (-apart) 0 (high + tall)) tall]
          | otherwise -> [slab (-apart) 0 0 (2 * wide) high (high + if style == Beams then 0.5 else tall)]
          where
            high = (snd (around (-apart) reach)).y + standHeight + room
      -- To the left (-1) or the right (1), up from the ground.
      beside room side along = case style of
        Towers -> [post round']
        Beams -> [post 0.4]
        Wings -> [slab (along + wide * sin sweep) (-(side * sweep)) (edge + side * (wide * cos sweep + deep * sin (abs sweep))) wide 0 top]
        _straight -> [slab along 0 (edge + side * wide) wide 0 top]
        where
          post thick = column corners (facing + pi / 2) thick 0 (spot along (edge + side * thick) top) top
          (least, most) = around along (if style == Beams then 0.4 else reach)
          edge = (if side < 0 then least.x else most.x) + side * (playerRadius + room)
          top = most.y + standHeight + higher
      spot along aside y = withY y (p.pos + along *^ dirOf facing 0 + aside *^ right)
      slab along turn aside half y0 y1 = cuboid (facing - turn) (spot along aside ((y0 + y1) / 2)) (V3 half ((y1 - y0) / 2) deep)
      -- The box around the feet while they are this close to a place along the flight: x is to the right.
      around along d = (foldl' vmin (V3 (1 / 0) (1 / 0) 0) box, foldl' vmax (V3 (-(1 / 0)) (-(1 / 0)) 0) box)
        where
          box = [q | q <- places, abs (q.z - along) < d + playerRadius + roomAt h]
      places = [V3 (dot right off) feet.y (dot (dirOf facing 0) off) | feet <- concat flights, let off = feet - p.pos, abs off.x < 12, abs off.z < 12]
  concatMap catMaybes <$> traverse (\side -> (`part` side) <$> spare) sides
  where
    beside' = [[OnRight], [Below, OnLeft], [Below, OnRight], [OnLeft, OnRight]]

-- | Whether a player who is at these places gets closer to a solid than that.
touches :: Double -> [Obstacle] -> [Vec] -> Bool
touches room solids = any (\p -> any (\o -> p.y < o.block.top && p.y > o.block.bottom + margin - room && all (\(out, offset) -> dot out p < offset - margin + room) o.faces) solids)
