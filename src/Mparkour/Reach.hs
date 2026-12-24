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

import Data.List (find)
import Data.Maybe (isJust)
import Mparkour.Clearance
import Mparkour.Config
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Sim (Action (..), Event (..), EventKind (..), dirOf, slingDir)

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
  | otherwise = Just (section.from + (far - left) *^ dir, min 1 (chargeRate * time))
  where
    toCrystal = section.crystal - (section.from + V3 0 (standHeight / 2) 0)
    dir = normalize toCrystal
    far = norm toCrystal - gaRelease / gaEase
    arriving = gaSteepRelease + (gaRelease - gaSteepRelease) * norm (horizontal dir)
    -- It slows down over the last metres.
    easing = (gaSpeed - arriving) / gaEase
    -- Getting up to speed costs this much of the way.
    lag = gaSpeed * gaSpeed / (2 * gaAccel) - gaSpeed * tickDt / 2
    cruise = far - gaSpeed * time + lag
    -- The speed falls with the distance left, so that decays exponentially.
    left
      | cruise >= easing = cruise
      | otherwise = (easing + arriving / gaEase) * exp (-(gaEase * (easing - cruise) / gaSpeed)) - arriving / gaEase

-- | A 'Leg' of a flight in space.
data Path = Path {at :: Vec, vel :: Vec, pull :: Double, lasts :: Double}

end :: Path -> Vec
end p = p.at + p.lasts *^ p.vel - V3 0 (p.pull * p.lasts * p.lasts / 2) 0

-- | The input that plays a launch from standing still, if that gets the player to the
-- checkpoint without touching a solid. They hold jump to glide for as long as it takes.
script :: [Obstacle] -> Section -> Launch -> Maybe [Event]
script solids section launch = do
  (feet, charge) <- gaAt section launch.after
  let to = section.to.cpCentre
      toCrystal = section.crystal - (section.from + V3 0 (standHeight - eyeBelowTop) 0)
      sling pitch = lerp slingMin slingMax charge *^ slingDir launch.yaw pitch
      -- The speed upward, then over the ground until the peak, and after it.
      (speed, before, over) = case launch.move of
        Sling pitch -> let v = sling pitch in (v.y, horizontal v, horizontal v)
        Superjump -> (lerp superjumpMin superjumpMax charge, 0, runSpeed *^ dirOf launch.yaw 0)
      -- The ticks slow the player down before they move them.
      climb = speed - gravity * tickDt / 2
      up' = Path feet (withY climb before) gravity (climb / gravity)
      dive = Path (end up') over gravity (glideFallSpeed / gravity)
      glide = Path (end dive) (withY (-glideFallSpeed) over) 0 hold
      fall = Path (end glide) glide.vel gravity (fallTime ((end glide).y - landing.y))
      -- A little above the ground, for rounding.
      landing = to + V3 0 0.01 0
      -- Glide until the fall from there ends at the checkpoint, or as close as that gets.
      high = (end dive).y - landing.y
      time = dot (to - end dive) over / dot over over
      hold = max 0 (min (high / glideFallSpeed) (time - sqrt (max 0 (2 * (high - glideFallSpeed * time) / gravity))))
      after s = Event (100 + 1000 * (launch.after + s)) launch.yaw
      release = up'.lasts + dive.lasts + hold
      -- From a standstill the player speeds up to 'runSpeed', as if they started later.
      forward = max 0.05 (up'.lasts - runSpeed / (2 * airAccel))
      ga = Path (section.from + V3 0 0.01 0) (feet - section.from) 0 1
  if climb > 0 && norm over > 1 && high > 0 && norm (end fall - to) <= section.to.cpRadius - margin && and [misses p s | s <- solids, p <- [ga, up', dive, glide, fall]]
    then
      Just $
        [Event 100 (yawTo toCrystal) (asin (toCrystal.y / norm toCrystal)) (Press GA)]
          ++ case launch.move of
            Sling pitch -> [after 0 pitch (Press Jump), after release pitch (Release Jump)]
            Superjump -> [after 0 0 (Press Crouch), after 0.05 0 (Press Jump), after forward 0 (Press Forward), after release 0 (Release Jump)]
          ++ [after 5 0 (Release a) | a <- [Crouch, Forward, GA]]
    else Nothing

-- | How long a fall takes that starts at a glide's speed.
fallTime :: Double -> Double
fallTime high = (sqrt (glideFallSpeed * glideFallSpeed + 2 * gravity * max 0 high) - glideFallSpeed) / gravity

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
misses p o = clear leg o.block [Side (dot out p.vel) (offset - dot out p.at) | (out, offset) <- o.faces] 0 p.lasts
  where
    leg = Leg{start = p.at.y, climb = p.vel.y, pull = p.pull, lasts = p.lasts}
