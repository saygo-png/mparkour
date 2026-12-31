-- | Ways to get from a checkpoint to the next with one GA, played in the sim.
module Mparkour.Ways where

import Data.Map.Strict qualified as Map
import GHC.Float (log)
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Sim

-- | For how many ticks the player eases down into a crouch before GA starts, and then up again.
-- GA carries that motion along, which bends it.
data Start
  = Start Int Int
  | -- | Or the player jumps out of the checkpoint, which uses the bhop, and GA starts in the air: which way they
    -- look, for how many ticks they run up, and how many later GA starts.
    Leap Double Int Int
  | -- | Or a slingshot out of another GA, after so many ticks, where they look, and in which tick the GA starts.
    Relay Int Double Double Int
  deriving stock (Show, Eq, Ord)

data Move
  = -- | A slingshot with this pitch.
    Sling Double
  | -- | One with the back key, which goes where this doesn't look: up when the pitch is down.
    BackSling Double
  | -- | A superjump, with forward pressed so many ticks after it.
    Superjump Int
  | -- | Letting go of GA, and gliding once that no longer launches.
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

leaps :: Start -> Bool
leaps = \case
  Start{} -> False
  _inTheAir -> True

-- | A way that works.
data Route = Route
  { way :: Way
  , seconds :: Double
  , trail :: [[Vec]]
  -- ^ Where the feet go: while GA pulls, from the launch on, and after a bhop.
  }
  deriving stock (Eq)

standingAt :: Level -> Int -> PlayerState
standingAt level n = (respawn level (newPlayer level){checkpoint = n}){grounded = True, bhopStored = True}

-- | How many ticks before GA the player starts to crouch.
begins :: Start -> Int
begins = \case
  Start down up' -> max 0 (down + up' - 1)
  Leap _ run air -> run + air
  Relay _ _ _ again -> again

-- | The player after each tick before a GA, and after each of that, for as long as they could launch out of it.
startedFrom :: Level -> PlayerState -> Start -> ([PlayerState], [PlayerState])
startedFrom level p s = takeWhile (isJust . (.ga)) <$> splitAt (begins s) (runLog level p (gaKeys level p s) (begins s + ticksIn 8))

gaFrom :: Level -> PlayerState -> Start -> [PlayerState]
gaFrom level p s = snd (startedFrom level p s)

-- | The keys that start a GA to the crystal.
gaKeys :: Level -> PlayerState -> Start -> [Event]
gaKeys level p s = case s of
  Start down up' -> aimed p ([(0, Press Crouch) | down > 0] ++ [(begins s, Press GA)] ++ [(if up' == 0 then begins s + 1 else down, Release Crouch) | down > 0])
  Leap side run _ -> andThen (keysAt side 0 [(0, Press Forward), (run, Press Jump), (run + 1, Release Jump)]) [Release Forward]
  Relay launch yaw pitch _ -> andThen (aimed p [(0, Press GA)] ++ keysAt yaw pitch [(launch, Press Jump), (launch + 1, Release Jump)]) [Release GA]
  where
    andThen keys done = keys ++ aimed (lastOr p (runLog level p keys (begins s))) [(begins s, key) | key <- done ++ [Press GA]]
    aimed q keys = concat [keysAt (yawTo toCrystal) (asin (normalize toCrystal).y) keys | toCrystal <- map (subtract (eyePos q)) (take 1 (activeCrystals level q))]

-- | Keys by their ticks. They come in the middle of a tick, so that rounding can't move them to another.
keysAt :: Double -> Double -> [(Int, EventKind)] -> [Event]
keysAt yaw pitch keys = sortOn (.evTime) [Event ((fromIntegral k + 0.5) * tickMs) yaw pitch key | (k, key) <- keys]

launchKeys :: Move -> [(Int, EventKind)]
launchKeys = \case
  Sling _ -> [(0, Press Jump)]
  BackSling _ -> [(0, Press Back), (0, Press Jump), (1, Release Back)]
  Superjump forward -> [(0, Press Crouch), (1, Press Jump), (forward, Press Forward)]
  Cancel -> [(0, Release GA), (ceiling (cancelWindow / tickDt), Press Jump)]

-- | The player after each tick from a launch on, by all of the keys, until they die.
playedKeys :: Level -> Double -> Double -> [(Int, EventKind)] -> PlayerState -> [PlayerState]
playedKeys level yaw pitch keys p = takeWhile ((== p.deaths) . (.deaths)) (runLog level p (keysAt yaw pitch keys) (ticksIn 16))

pitchOf :: Move -> Double
pitchOf = \case
  Sling at -> at
  BackSling at -> at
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

-- | A way that works, from the player after each tick before its GA, of that and of its flight.
routeOf :: Way -> ([PlayerState], [PlayerState]) -> [PlayerState] -> Route
routeOf way (started, pulled) flight = Route{way, seconds = tickDt * fromIntegral (begins way.start + way.after + length flight), trail = map (map (.pos)) (started <> take way.after pulled : if null later then [flight] else [before ++ take 1 later, later])}
  where
    (before, later) = case break (uncurry bhopped) (zip flight (drop 1 flight)) of
      (a, b) -> (map fst a, if null b then [] else map snd b)

-- | The techs of a way, and when to launch.
describe :: Way -> Text
describe w = begun <> " + " <> techOf w <> angle <> memptyIfFalse (isJust w.bhop) " + bhop" <> ", launch after " <> decimals 2 (tickDt * fromIntegral w.after) <> " s"
  where
    begun = case w.start of
      Start 0 _ -> "GA"
      Start _ 0 -> "crouch GA"
      Leap{} -> "jump + orb + GA"
      Relay{} -> "GA + sling + orb + GA"
      _up -> "reverse crouch GA"
    angle = case w.move of
      Superjump _ -> ""
      Cancel -> ""
      _sling -> " " <> show (round (pitchOf w.move * 180 / pi) :: Int) <> "°"

-- | The name of a way's launch.
techOf :: Way -> Text
techOf w = case w.move of
  Sling pitch -> if w.end <= 1 && pitch < 0 then "slingdown" else "sling"
  BackSling _ -> "backwards sling"
  Superjump _ -> "SJ"
  Cancel -> "cancel"

-- | A level with only the solids around the way from a checkpoint to the next. The sim checks every
-- solid in each tick.
nearby :: Level -> Int -> Level
nearby level n = level{solids = filter (isBeside 12 places . (.poly)) level.solids}
  where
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
      [ ((start, kind),) <$> listToMaybe (mapMaybe (\end -> let w = way{end} in routeOf w (started, pulled) <$> arrives (flownOn around w q)) ends)
      | Just goal <- [level.checkpoints !? (n + 1)]
      , start <- [plain, crouchGa, reverseCrouchGa]
      , let (started, pulled) = startedFrom around p start
      , (after, q) <- drop 2 (everyNth (ticksIn 0.08) (zip [1 ..] pulled))
      , (kind, move) <- [(0 :: Int, Sling (k * pi / 18)) | k <- [0 .. 5]] ++ [(1, Superjump (ticksIn 0.5)), (2, Cancel), (3, Sling (-(pi / 4)))]
      , let way = Way{start, after, heading = yawTo (goal.cpCentre - q.pos), move, bhop = Nothing, end = maxBound}
            ends = if kind == 3 then [1] else take 3 (everyNth (ticksIn 0.05) [t | (t, s) <- zip [1 ..] (flownOn around way q), falls goal s]) ++ [maxBound]
      ]
    -- Whether a fall from there lands in a checkpoint.
    falls goal s = down >= 0 && norm (horizontal (s.pos + time *^ s.vel - goal.cpCentre)) < goal.cpRadius
      where
        down = s.pos.y - goal.cpCentre.y
        time = (s.vel.y + sqrt (s.vel.y * s.vel.y + 2 * gravity * max 0 down)) / gravity
    everyNth k = \case
      x : xs -> x : everyNth k (drop (k - 1) xs)
      [] -> []
