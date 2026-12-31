-- | Runs as their inputs, and ghosts that play them in the sim: the other players of a room, who only
-- send theirs, and the player's own best run. So a ghost can only do what the rules allow (AGENTS.md section 12).
module Mparkour.Ghosts where

import Data.Sequence ((|>))
import Data.Sequence qualified as Seq
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Procedural (Recipe)
import Mparkour.Sim
import Mparkour.Sim qualified as Sim

-- | Where a course comes from, so that everyone can make it.
data Origin
  = -- | A map, by its file name. It is empty while there is no course.
    FromFile Text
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
  deriving stock (Eq)

-- | A completed run: how long it took, and when it was finished ("" if that wasn't saved).
data Run = Run {seconds :: Double, date :: Text}
  deriving stock (Eq, Show, Read)

-- | The inputs of a tick as text, to send or save them.
tickToText :: [Event] -> Text
tickToText inputs = show [(e.evYaw, e.evPitch, e.evKind) | e <- inputs]

tickFromText :: Text -> [Event]
tickFromText text = [Event 0 evYaw evPitch evKind | (evYaw, evPitch, evKind) <- concat (readText text)]

-- | A run from its start and its ticks, each in a line. The ticks are only read when they are played, as all of them take
-- long.
logFromText :: Text -> Maybe Log
logFromText text = do
  (start, ticks) <- uncons (lines text)
  (`Log` Seq.fromList (map tickFromText ticks)) <$> readText start

-- | Someone on a course, the player here or a ghost, after the last two ticks.
data Body = Body
  { before :: PlayerState
  , now :: PlayerState
  , played :: Int
  -- ^ How many ticks there were.
  , bhop :: Maybe (Double, Int)
  -- ^ The height of the ground at the last bhop, and its tick.
  }

-- | Before the first tick.
bodyOf :: PlayerState -> Body
bodyOf p = Body{before = p, now = p, played = 0, bhop = Nothing}

-- | One tick later, with its events.
moveOn :: Level -> [Event] -> Body -> Body
moveOn level events b = Body{before = b.now, now, played = b.played + 1, bhop = if bhopped b.now now then Just (now.pos.y, b.played) else b.bhop}
  where
    now = tickPlayer level events b.now

standing :: Level -> Start -> PlayerState
standing level s = (newPlayer level){Sim.yaw = s.yaw, Sim.pitch = s.pitch, Sim.held = s.held}

-- | Adds the inputs of a tick.
record :: [Event] -> Log -> Log
record events r = foldr seq r{inputs = r.inputs |> needed} needed
  where
    -- Every input has the look at its time, so a mere look before another changes nothing.
    needed = [e | (e, later) <- zip events (drop 1 (True <$ events) <> [False]), e.evKind /= Look || not later]

data Ghost = Ghost
  { name :: Text
  , heard :: Log
  , tries :: [Int]
  -- ^ What is known of a procedural map that it is on: which tries worked.
  , from :: PlayerState
  -- ^ The player before the inputs that were heard.
  , body :: Body
  , time :: Double
  -- ^ In ticks, between the last two that were played.
  }

-- | A ghost that plays the inputs of a run from a state on.
ghostOf :: Text -> PlayerState -> Log -> Ghost
ghostOf name from heard = Ghost{name, heard, tries = [], from, body = bodyOf from, time = 0}

-- | Back to where it began.
rewound :: Ghost -> Ghost
rewound g = g{body = bodyOf g.from, time = 0}

-- | A ghost after hearing new inputs, and sometimes also the start of the run, the tries that worked for its course,
-- and the player's state after those inputs. A ghost that already plays the run needs only the inputs. Any other goes
-- on from the state.
hear :: Text -> Maybe (Start, [Int], PlayerState) -> Seq [Event] -> Maybe Ghost -> Maybe Ghost
hear name latest inputs old = case (latest, old) of
  (Just (start, tries, p), _) | not (any (plays start) old) -> Just (ghostOf name p (Log start mempty)){tries}
  (_, Just g) -> Just g{name, tries = maybe g.tries (\(_, tries, _) -> tries) latest, heard = g.heard{inputs = g.heard.inputs <> inputs}}
  (_, Nothing) -> Nothing
  where
    plays start g = g.body.played > 0 && g.heard.start == start

-- | Moves a ghost on by some ms, on the level that is played here if it is the ghost's too.
follow :: Double -> Maybe Level -> Ghost -> Ghost
follow _ Nothing g = rewound g
follow ms (Just level) g = playOn level (ceiling time - g.body.played) (const True) g{time}
  where
    known = fromIntegral (length g.heard.inputs)
    -- About 12 ticks behind, so that it moves smoothly though its inputs come in parts. It catches up
    -- on what it missed with up to 30 ticks in a frame.
    speed = max 0.5 (1 + 0.05 * (known - g.time - 12))
    time = min (g.time + speed * ms / tickMs) (min known (fromIntegral g.body.played + 30))

-- | Moves the ghost of a finished run to where it was at a time of the run's timer, in ticks. It starts
-- again when the timer does, and catches up on a pause of its own with up to 30 ticks in a frame.
race :: Double -> Level -> Ghost -> Ghost
race at level g = there{time = fromIntegral there.body.played - 1 + clamp01 (at - fromIntegral there.body.before.ticks)}
  where
    there = playOn level 30 ((< at) . fromIntegral . (.ticks)) (if fromIntegral g.body.before.ticks > at then rewound g else g)

-- | Plays at most so many ticks more, while this holds for the player.
playOn :: Level -> Int -> (PlayerState -> Bool) -> Ghost -> Ghost
playOn level most goesOn g = g{body = foldl' tick g.body (Seq.take most (Seq.drop g.body.played g.heard.inputs))}
  where
    tick b events = if goesOn b.now then moveOn level events b else b
