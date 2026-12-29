-- | The other players of a room, as ghosts. A player sends only their inputs, and everyone else
-- plays them in their own sim. So a ghost can only do what the rules allow (AGENTS.md section 12).
module Mparkour.Ghosts (
  Origin (..),
  Start (..),
  Log (..),
  standing,
  record,
  Ghost (..),
  hear,
  follow,
) where

import Data.Foldable (toList)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Mparkour.Config (tickMs)
import Mparkour.Level
import Mparkour.Procedural (Recipe)
import Mparkour.Sim

-- | Where a course comes from, so that everyone can make it.
data Origin
  = -- | A map, by its file name. It is empty while there is no course.
    FromFile String
  | -- | An infinite course, by its first yaw and its seed.
    Endless Double Int
  | Made Recipe
  deriving stock (Eq, Show, Read)

-- | The start of a run: which of the player's runs it is, where, and the look and the keys held.
data Start = Start {number :: Int, origin :: Origin, yaw :: Double, pitch :: Double, held :: Set Action}
  deriving stock (Eq, Show, Read)

-- | A run as its inputs.
data Log = Log
  { start :: Start
  , inputs :: Seq [Event]
  -- ^ Those of each tick.
  }

standing :: Level -> Start -> PlayerState
standing level s = (newPlayer level){yaw = s.yaw, pitch = s.pitch, held = s.held}

-- | Adds the inputs of a tick.
record :: [Event] -> Log -> Log
record events r = foldr seq r{inputs = r.inputs |> needed} needed
  where
    -- Every input has the look at its time, so a mere look before another changes nothing.
    needed = [e | (e, later) <- zip events (drop 1 (True <$ events) <> [False]), e.evKind /= Look || not later]

data Ghost = Ghost
  { name :: String
  , heard :: Log
  , played :: Int
  , before :: PlayerState
  , now :: PlayerState
  -- ^ After the last two ticks that were played.
  , time :: Double
  -- ^ In ticks, between those two.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  }

-- | A ghost after hearing the start of a run and its inputs so far, or without a start only new inputs.
hear :: String -> Maybe Start -> Seq [Event] -> Maybe Ghost -> Maybe Ghost
hear name start inputs old = case (start, old) of
  (Nothing, Just g) -> Just g{heard = g.heard{inputs = g.heard.inputs <> inputs}}
  (Just s, Just g) | s == g.heard.start -> Just g{name, heard = g.heard{inputs}}
  (Just s, _) -> Just Ghost{name, heard = Log s inputs, played = 0, before = nowhere, now = nowhere, time = 0, bhop = Nothing}
  (Nothing, Nothing) -> Nothing
  where
    nowhere = newPlayer emptyLevel

-- | Moves a ghost on by some ms, on the level that is played here if it is the ghost's too.
follow :: Double -> Maybe Level -> Ghost -> Ghost
follow _ Nothing g = g{played = 0, time = 0, bhop = Nothing}
follow ms (Just level) g = foldl' tick g{time, before, now} (Seq.take (ceiling time - g.played) (Seq.drop g.played g.heard.inputs))
  where
    (before, now) = if g.played == 0 then (standing level g.heard.start, before) else (g.before, g.now)
    tick g' events = g'{before = g'.now, now = next, played = g'.played + 1, bhop = if bhopped g'.now next then Just (next.pos.y, g'.played) else g'.bhop}
      where
        next = tickPlayer level (toList events) g'.now
    known = fromIntegral (length g.heard.inputs)
    -- About 12 ticks behind, so that it moves smoothly though its inputs come in parts. It catches up
    -- on what it missed with up to 30 ticks in a frame.
    speed = max 0.5 (1 + 0.05 * (known - g.time - 12))
    time = min (g.time + speed * ms / tickMs) (min known (fromIntegral g.played + 30))
