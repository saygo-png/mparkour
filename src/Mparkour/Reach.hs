-- | The passability checker: can a player get from one checkpoint to the next with one GA?
--
-- It answers with formulas for whole flights, from the constants of "Mparkour.Config", so
-- it takes no sim ticks. A GA is a straight line, and a launch goes up, down, glides and
-- falls. "Mparkour.Clearance" says whether one of those touches a solid.
--
-- What it says can be done, can be done in the sim, which the tests play. It may miss a
-- way that needs steering, a bhop or a wall.
module Mparkour.Reach (
  Section (..),
  Launch (..),
  Move (..),
  Slack (..),
  Obstacle (..),
  obstacle,
  solve,
  forgiving,
  offBy,
  script,
) where

import Data.List (find, mapAccumL)
import Data.Maybe (isJust)
import Mparkour.Clearance
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Sim (Action (..), Event (..), EventKind (..), arrivalSpeed, chargeOf, dirOf, launchVelocity, stopFrom)

-- | The way from one checkpoint to the next.
data Section = Section
  { from :: Vec
  -- ^ Where the player stands.
  , crystal :: Vec
  , to :: Checkpoint
  }

-- | How a player launches out of GA.
data Launch = Launch
  { after :: Double
  -- ^ Seconds since GA started.
  , yaw :: Double
  , move :: Move
  }
  deriving stock (Show, Eq)

data Move
  = -- | A slingshot with this pitch.
    Sling Double
  | -- | A superjump, with forward pressed at its peak.
    Superjump
  deriving stock (Show, Eq)

-- | How far off the player's launch may be.
data Slack = Slack
  { timing :: Double
  -- ^ In seconds, early or late.
  , aim :: Double
  -- ^ In radians, to any side.
  }

-- | A launch that gets the player through a section, even when it's off by the slack.
solve :: [Obstacle] -> Slack -> Section -> Maybe Launch
solve solids slack section
  | norm (section.crystal - eye) > gaRange || null landing || any (segmentHitsPoly eye section.crystal . (.poly)) solids = Nothing
  | otherwise = find (forgiving solids slack section) landing
  where
    eye = section.from + V3 0 (standHeight - eyeBelowTop) 0
    -- Those that would work without solids. Few do, so this comes first.
    landing =
      [ launch
      | after <- [0.4, 0.5 .. 1.6]
      , Just (feet, _) <- [gaAt section after]
      , move <- map (Sling . (* (pi / 180))) [10, 0, 20, -10, 30, 40, 50] ++ [Superjump]
      , let launch = Launch{after, yaw = yawTo (section.to.cpCentre - feet), move}
      , forgiving [] slack section launch
      ]

yawTo :: Vec -> Double
yawTo v = atan2 (-v.x) (-v.z)

-- | Whether a launch works, also when it is off by the slack.
forgiving :: [Obstacle] -> Slack -> Section -> Launch -> Bool
forgiving solids slack section launch = all (isJust . script solids section) (launch : offBy slack launch)

-- | The launches that are off by as much as the slack allows, in every way at once.
offBy :: Slack -> Launch -> [Launch]
offBy slack launch =
  [ launch{after = launch.after + late, yaw = launch.yaw + left, move}
  | late <- [-slack.timing, slack.timing]
  , left <- [-slack.aim, slack.aim]
  , move <- case launch.move of
      Sling pitch -> [Sling (pitch - slack.aim), Sling (pitch + slack.aim)]
      Superjump -> [Superjump]
  ]

-- | Where GA has taken the player (their feet) after some seconds, and the charge. Not
-- after it stops pulling, or for a crystal so close that it never gets to full speed.
gaAt :: Section -> Double -> Maybe (Vec, Double)
gaAt section time
  | far <= easing || time < 0.1 || left <= 0 = Nothing
  | otherwise = Just (section.from + (far - left) *^ dir, chargeOf time)
  where
    centre = section.from + V3 0 (standHeight / 2) 0
    toStop = stopFrom centre section.crystal - centre
    dir = normalize toStop
    far = norm toStop
    -- It slows down over the last metres.
    easing = (gaSpeed - gaRelease) / gaEase
    -- The speed it slows down to changes a little on the way. This is it halfway.
    slowest = arrivalSpeed gaRelease ((gaSpeed + gaRelease) / 2 *^ dir)
    rate = (gaSpeed - slowest) / easing
    -- Getting up to speed costs this much of the way.
    lag = gaSpeed * gaSpeed / (2 * gaAccel) - gaSpeed * tickDt / 2
    cruise = far - gaSpeed * time + lag
    -- The speed falls with the distance left, so that decays exponentially.
    left
      | cruise >= easing = cruise
      | otherwise = (easing + slowest / rate) * exp (-(rate * (easing - cruise) / gaSpeed)) - slowest / rate

-- | How far a launch gets over the ground in some seconds, and how fast it still is then.
covered :: Double -> Double -> (Double, Double)
covered v s
  | v <= runSpeed || s <= boostTime = (v * s, v)
  | otherwise = (v * boostTime + runSpeed * late + extra * (1 - slowed) / airDrain, runSpeed + extra * slowed)
  where
    late = s - boostTime
    extra = v - runSpeed
    slowed = exp (-(airDrain * late))

-- | How long a launch takes to get that far over the ground (Newton's method).
timeTo :: Double -> Double -> Double
timeTo v far = closer (closer (closer (closer (far / v))))
  where
    closer s = let (at, now) = covered v s in s + (far - at) / now

-- | A 'Leg' of a flight in space.
data Path = Path {at :: Vec, vel :: Vec, pull :: Double, lasts :: Double}

-- | The input that plays a launch from standing still, if that gets the player to the
-- checkpoint without touching a solid. They hold jump to glide for as long as it takes.
script :: [Obstacle] -> Section -> Launch -> Maybe [Event]
script solids section launch = do
  (feet, charge) <- gaAt section start
  let to = section.to.cpCentre
      toCrystal = section.crystal - (section.from + V3 0 (standHeight - eyeBelowTop) 0)
      flying = launchVelocity charge $ case launch.move of
        Sling pitch -> dirOf launch.yaw pitch
        Superjump -> up
      -- The player moves for a tick before gravity slows them down.
      climb = flying.y + gravity * tickDt / 2
      rise = climb / gravity
      -- The direction over the ground, how far the player is that way after some seconds,
      -- and when they are above the checkpoint.
      (ahead, over, arrival) = case launch.move of
        Sling _ -> let v = norm (horizontal flying) in (normalize (horizontal flying), fst . covered v, timeTo v away)
        Superjump -> (dirOf launch.yaw 0, \s -> runSpeed * max 0 (s - rise), rise + away / runSpeed)
      away = dot (to - feet) ahead
      -- A little above the ground, for rounding.
      landing = to.y + 0.01
      -- From the peak the speed eases to that of the glide. A fall from the peak with this
      -- pull ends up at the same height.
      divePull = gravity / (2 * log 2)
      dive = glideFallSpeed / divePull
      high = feet.y + climb * rise / 2 - glideFallSpeed * dive / 2 - landing
      -- Glide until the fall from there ends at the checkpoint, or as close as that gets.
      left = arrival - rise - dive
      hold = max 0 (min (high / glideFallSpeed) (left - sqrt (max 0 (2 * (high - glideFallSpeed * left) / gravity))))
      drop' = high - glideFallSpeed * hold
      falling = fallTime drop'
      ((total, _), flight) =
        concat
          <$> mapAccumL
            (\(t, y) (lasts, v, pull) -> ((t + lasts, y + v * lasts - pull * lasts * lasts / 2), legs t y lasts v pull))
            (0, feet.y)
            [ (rise, climb, gravity)
            , (dive, 0, divePull)
            , (hold, -glideFallSpeed, 0)
            , (falling, -glideFallSpeed, 2 * (drop' - glideFallSpeed * falling) / (falling * falling))
            ]
      -- A part of the flight, cut where the player slows down over the ground.
      legs t y lasts v pull =
        [ Path (withY (y + v * a - pull * a * a / 2) (feet + over (t + a) *^ ahead)) (withY (v - pull * a) (((over (t + b) - over (t + a)) / (b - a)) *^ ahead)) pull (b - a)
        | let cuts = 0 : filter (\c -> c > 0 && c < lasts) (map (subtract t . (boostTime +)) [0, 0.15, 0.35, 0.6, 1, 1.6]) ++ [lasts]
        , (a, b) <- zip cuts (drop 1 cuts)
        , b > a
        ]
      release = rise + dive + hold
      -- From a standstill the player speeds up to 'runSpeed', as if they started later.
      forward = max 0.05 (rise - runSpeed / (2 * airAccel))
      ga = Path (section.from + V3 0 0.01 0) (feet - section.from) 0 1
  if climb > 0 && away > 0 && high > 0 && norm (horizontal (feet + over total *^ ahead - to)) <= section.to.cpRadius - margin && and [misses p s | s <- solids, p <- ga : flight]
    then
      Just $
        [Event begin (yawTo toCrystal) (asin (toCrystal.y / norm toCrystal)) (Press GA)]
          ++ case launch.move of
            Sling pitch -> [after 0 pitch (Press Jump), after release pitch (Release Jump)]
            Superjump -> [after 0 0 (Press Crouch), after 0.05 0 (Press Jump), after forward 0 (Press Forward), after release 0 (Release Jump)]
          ++ [after 5 0 (Release a) | a <- [Crouch, Forward, GA]]
    else Nothing
  where
    -- Inputs come in the middle of a tick, so that rounding can't move them to another.
    onTick s = tickDt * fromIntegral (round (s / tickDt) :: Int)
    begin = 6.5 * tickMs
    start = onTick launch.after
    after s = Event (begin + 1000 * (start + onTick s)) launch.yaw

-- | How long a fall takes that starts at a glide's speed.
fallTime :: Double -> Double
fallTime high = (acosh (cosh began * exp (gravity * max 0 high / (fallSpeed * fallSpeed))) - began) * fallSpeed / gravity
  where
    began = atanh (glideFallSpeed / fallSpeed)

-- | How far the checker keeps the player away from solids and from a checkpoint's edge.
margin :: Double
margin = 0.25

-- | A solid, and what the checker needs to know about it: its heights, and which way its
-- sides face with how far out they are. It is grown by the player's size, so that they are
-- a point, their feet. Slanted sides count as upright ones, out where they reach furthest.
data Obstacle = Obstacle {poly :: Poly, block :: Block, faces :: [(Vec, Double)]}

obstacle :: Poly -> Obstacle
obstacle poly =
  Obstacle
    { poly
    , block = Block{bottom = poly.polyMin.y - standHeight - margin, top = poly.polyMax.y}
    , faces =
        [ (out, foldr (max . dot out) (dot out a) corners + playerRadius + margin)
        | a : b : c : _ <- polyFaces poly
        , let n = horizontal (cross (b - a) (c - a))
        , norm n > 1e-6
        , let out = normalize n
        ]
    }
  where
    corners = concat (polyFaces poly)

-- | Whether a player whose feet follow a path touches no part of a solid.
misses :: Path -> Obstacle -> Bool
misses p o = any beside o.faces || clear leg o.block [Side (dot out p.vel) (offset - dot out p.at) | (out, offset) <- o.faces] 0 p.lasts
  where
    leg = Leg{start = p.at.y, climb = p.vel.y, pull = p.pull, lasts = p.lasts}
    -- Most solids are on one side of the whole path. 'clear' would find the same, but slowly.
    beside (out, offset) = dot out p.at > offset && dot out (p.at + p.lasts *^ p.vel) > offset
