-- | Ways to get from a checkpoint to the next with one GA, played in the sim.
module Mparkour.Ways (
  ticksIn,
  Start (..),
  settled,
  charged,
  plain,
  crouchGa,
  reverseCrouchGa,
  Move (..),
  Way (..),
  Route (..),
  standingAt,
  gaFrom,
  begins,
  flown,
  flownOn,
  playedKeys,
  pitchOf,
  keysOf,
  yawTo,
  nearby,
  arrives,
  routeOf,
  describe,
  techOf,
  waysThrough,
) where

import Data.List (sortOn, (!?))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Sim
import Text.Printf (printf)

-- | For how many ticks the player eases down into a crouch before GA starts, and then up again.
-- GA carries that motion along, which bends it.
data Start = Start {downFor :: Int, upFor :: Int}
  deriving stock (Show, Eq, Ord)

data Move
  = -- | A slingshot with this pitch.
    Sling Double
  | -- | A superjump, with forward pressed so many ticks after it.
    Superjump Int
  | -- | Letting go of GA.
    Cancel
  deriving stock (Show, Eq)

-- | One GA, a launch, and when the player glides. They do that by holding jump.
data Way = Way
  { start :: Start
  , after :: Int
  -- ^ The ticks from the start of GA to the launch. The others count from there.
  , heading :: Double
  , move :: Move
  , bhop :: Maybe (Int, Int)
  -- ^ When the glide before a bhop ends, and when jump is pressed for it.
  , end :: Int
  -- ^ When the last glide ends.
  }
  deriving stock (Show, Eq)

-- | How many ticks some seconds are.
ticksIn :: Double -> Int
ticksIn time = round (time / tickDt)

-- | After so many ticks the height hardly moves any more when the player crouches.
settled :: Int
settled = ceiling (log 128 / (crouchEase * tickDt))

-- | From this tick of GA on, launches stay the same.
charged :: Int
charged = ceiling ((chargeDelay + chargeTime) / tickDt)

-- | The usual starts.
plain, crouchGa, reverseCrouchGa :: Start
plain = Start 0 0
crouchGa = Start 2 0
reverseCrouchGa = Start settled 2

-- | A way that works.
data Route = Route
  { way :: Way
  , seconds :: Double
  , trail :: [[Vec]]
  -- ^ Where the feet go: while GA pulls, from the launch on, and after a bhop.
  }

instance Eq Route where
  a == b = a.way == b.way && a.trail == b.trail

standingAt :: Level -> Int -> PlayerState
standingAt level n = (newPlayer level){pos = maybe 0 (.cpCentre) at, gaLeft = maybe (Uses 1) (.cpGa) at, checkpoint = n, grounded = True, bhopStored = True}
  where
    at = level.checkpoints !? n

-- | How many ticks before GA the player starts to crouch.
begins :: Start -> Int
begins s = max 0 (s.downFor + s.upFor - 1)

-- | The player after each tick of a GA, for as long as they could launch out of it.
gaFrom :: Level -> PlayerState -> Vec -> Start -> [PlayerState]
gaFrom level p crystal s = takeWhile (isJust . (.ga)) (drop before (runLog level p (keysAt (yawTo toCrystal) (asin (normalize toCrystal).y) keys) (before + ticksIn 8)))
  where
    before = begins s
    toCrystal = crystal - eyePos p
    keys = [(0, Press Crouch) | s.downFor > 0] ++ [(before, Press GA)] ++ [(if s.upFor == 0 then before + 1 else s.downFor, Release Crouch) | s.downFor > 0]

yawTo :: Vec -> Double
yawTo v = atan2 (-v.x) (-v.z)

-- | Keys by their ticks. They come in the middle of a tick, so that rounding can't move them to another.
keysAt :: Double -> Double -> [(Int, EventKind)] -> [Event]
keysAt yaw pitch keys = sortOn (.evTime) [Event ((fromIntegral k + 0.5) * tickMs) yaw pitch key | (k, key) <- keys]

launchKeys :: Move -> [(Int, EventKind)]
launchKeys = \case
  Sling _ -> [(0, Press Jump)]
  Superjump forward -> [(0, Press Crouch), (1, Press Jump), (forward, Press Forward)]
  Cancel -> [(0, Release GA), (1, Press Jump)]

-- | The player after each tick from a launch on, until they die.
flown :: Level -> Double -> Move -> [(Int, EventKind)] -> PlayerState -> [PlayerState]
flown level yaw move keys = playedKeys level yaw (pitchOf move) (launchKeys move ++ keys)

-- | The same from all of the keys.
playedKeys :: Level -> Double -> Double -> [(Int, EventKind)] -> PlayerState -> [PlayerState]
playedKeys level yaw pitch keys p = takeWhile ((== p.deaths) . (.deaths)) (runLog level p (keysAt yaw pitch keys) (ticksIn 16))

pitchOf :: Move -> Double
pitchOf = \case
  Sling at -> at
  _other -> 0

-- | The keys of a way from its launch on, which is the first of them.
keysOf :: Way -> [(Int, EventKind)]
keysOf w = launchKeys w.move ++ concat [[(ends, Release Jump), (again, Release GA), (again, Press Jump)] | Just (ends, again) <- [w.bhop]] ++ [(w.end, Release Jump)]

flownOn :: Level -> Way -> PlayerState -> [PlayerState]
flownOn level w = playedKeys level w.heading (pitchOf w.move) (keysOf w)

-- | A flight up to the next checkpoint, if it gets there.
arrives :: [PlayerState] -> Maybe [PlayerState]
arrives states = case break ((> maybe 0 (.checkpoint) (listToMaybe states)) . (.checkpoint)) states of
  (before, there : _) -> Just (before ++ [there])
  _never -> Nothing

-- | A way that works, from the player after each tick of its GA and of its flight.
routeOf :: Way -> [PlayerState] -> [PlayerState] -> Route
routeOf way pulled flight = Route{way, seconds = tickDt * fromIntegral (begins way.start + way.after + length flight), trail = map (map (.pos)) (take way.after pulled : if null later then [flight] else [before ++ take 1 later, later])}
  where
    (before, later) = case break (uncurry bhopped) (zip flight (drop 1 flight)) of
      (a, b) -> (map fst a, if null b then [] else map snd b)

-- | The techs of a way, and when to launch.
describe :: Way -> String
describe w = begun <> " + " <> techOf w <> angle <> concat [" + bhop" | isJust w.bhop] <> printf ", launch after %.2f s" (tickDt * fromIntegral w.after)
  where
    begun = case w.start of
      Start 0 _ -> "GA"
      Start _ 0 -> "crouch GA"
      _up -> "reverse crouch GA"
    angle = case w.move of
      Sling pitch -> " " <> show (round (pitch * 180 / pi) :: Int) <> "°"
      _other -> ""

-- | The name of a way's launch.
techOf :: Way -> String
techOf w = case w.move of
  Sling pitch -> if w.end <= 1 && pitch < 0 then "slingdown" else "sling"
  Superjump _ -> "SJ"
  Cancel -> "cancel"

-- | A level with only the solids around the way from a checkpoint to the next. The sim checks every
-- solid in each tick.
nearby :: Level -> Int -> Level
nearby level n = level{solids = filter (close . (.poly)) level.solids}
  where
    close poly = and [any ((> axis poly.polyMin - 12) . axis) places && any ((< axis poly.polyMax + 12) . axis) places | axis <- [(.x), (.z)]]
    places = take 1 (activeCrystals level (standingAt level n)) ++ map (.cpCentre) (take 2 (drop n level.checkpoints))

-- | The ways to the next checkpoint: the fastest of each kind that is known after each step of a search. It
-- tries launches some ticks apart that aim at the checkpoint, and glides that end where the fall leads there.
waysThrough :: Level -> Int -> [[Route]]
waysThrough level n = map (sortOn (.seconds) . Map.elems) (scanl (\known -> maybe known (\(kind, r) -> Map.insertWith faster kind r known)) Map.empty found)
  where
    p = standingAt level n
    around = nearby level n
    faster a b = if a.seconds < b.seconds then a else b
    found =
      [ ((start, kind),) <$> listToMaybe (mapMaybe (\end -> let w = way{end} in routeOf w pulled <$> arrives (flownOn around w q)) ends)
      | Just goal <- [level.checkpoints !? (n + 1)]
      , crystal <- take 1 (activeCrystals level p)
      , start <- [plain, crouchGa, reverseCrouchGa]
      , let pulled = gaFrom around p crystal start
      , (after, q) <- drop 2 (every (ticksIn 0.08) (zip [1 ..] pulled))
      , (kind, move) <- [(0 :: Int, Sling (k * pi / 18)) | k <- [0 .. 5]] ++ [(1, Superjump (ticksIn 0.5)), (2, Cancel), (3, Sling (-(pi / 4)))]
      , let way = Way{start, after, heading = yawTo (goal.cpCentre - q.pos), move, bhop = Nothing, end = maxBound}
            ends = if kind == 3 then [1] else take 3 (every (ticksIn 0.05) [t | (t, s) <- zip [1 ..] (flownOn around way q), falls goal s]) ++ [maxBound]
      ]
    -- Whether a fall from there lands in a checkpoint.
    falls goal s = down >= 0 && norm (horizontal (s.pos + time *^ s.vel - goal.cpCentre)) < goal.cpRadius
      where
        down = s.pos.y - goal.cpCentre.y
        time = (s.vel.y + sqrt (s.vel.y * s.vel.y + 2 * gravity * max 0 down)) / gravity
    every k = \case
      x : xs -> x : every k (drop (k - 1) xs)
      [] -> []
