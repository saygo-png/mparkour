{-# LANGUAGE DuplicateRecordFields #-}

-- | A way out of a GA, and gates around it that only let precise inputs through.
module Mparkour.Plan (Plan (..), planOf, levelOf, flightsOf, longest) where

import Control.Monad ((<=<))
import Control.Monad.State.Strict (lift)
import Data.Set qualified as Set
import Mparkour.Gate
import Mparkour.Geometry
import Mparkour.Level as Level
import Mparkour.Player
import Mparkour.Prelude
import Mparkour.Pull as Pull
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Sim
import Mparkour.Track
import Mparkour.Ways

-- | A way, the checkpoint where it ends, and what is around it.
data Plan = Plan
  { way :: Way
  , ring :: Vec
  -- ^ The middle of the checkpoint.
  , stand :: [Obstacle]
  -- ^ What that is on.
  , pillar :: [Obstacle]
  -- ^ For a bhop.
  , across :: [Gate]
  -- ^ Across its flight.
  }

-- | The section of a plan, with some more obstacles.
levelOf :: Pull -> Plan -> [Obstacle] -> Level
levelOf pull plan more = l{Level.orbs = l.orbs <> map (`orbOf` 0) plan.across}
  where
    l = levelWith pull (map (.bar) plan.across) (plan.stand <> plan.pillar <> more) (Just (circleAt pull.site.h plan.ring))

-- | The flights there of the plan's way and of those that are a bit off, if all of them get to the checkpoint.
flightsOf :: Pull -> Plan -> [Obstacle] -> Maybe [[PlayerState]]
flightsOf pull plan more = traverse (arrives <=< flown (levelOf pull plan more) pull.states) (offsOf pull.site plan.way)

-- | The longest way in ticks, which keeps a map snappy.
longest :: Site -> Int
longest site = ticksIn (2.7 * site.eased)

-- | A flight that ends on the ground or on a platform, maybe after a bhop, and its gates.
planOf :: Pull -> Draw Plan
planOf pull@Pull{site, trick} = do
  move <- case trick.exit of
    Forwards -> Sling <$> within (-0.2) 0.9
    Backwards -> BackSling <$> within (-0.9) 0.1
    Downwards -> Sling <$> within (-1) (-0.7)
    Upwards -> Superjump . ticksIn <$> oneOf [0.03, 0.5, 0.9]
    LetGo -> pure Cancel
  after <- (soonest +) . floor <$> within 0 (fromIntegral (latest - soonest))
  let dives = trick.exit == Downwards
      way = (wayOut pull after move){end = if dives then 1 else maxBound}
  glide <- lift (flown (levelWith pull [] [] Nothing) pull.states way)
  leg <- if trick.bhops then bounced pull way glide else pure Leg{by = way, pillar = [], states = glide, since = 0}
  -- Then it comes down somewhere below its peak.
  let peak = highestOf (drop leg.since leg.states)
      -- It stays low, unless the fall would take too long.
      highest = max (peak - 9) (site.recipe.heights * harder 7 14 14 h)
  onGround <- chance 0.3
  high <- if onGround || site.recipe.heights <= 0 then pure 0 else floorAt <$> within (min peak highest - 6) (min (peak - 0.3) highest)
  end <- if dives && not trick.bhops then pure 1 else glideEnd h leg.states leg.since
  (_, spot) <- lift (landsOn high (max leg.since end) =<< flown (levelWith pull [] leg.pillar Nothing) pull.states leg.by{end})
  guard (norm (horizontal (spot - (startOf site).cpCentre)) > 9)
  let ring = withY high spot
  stand <- standFor pull 0.6 ring
  gated pull Plan{way = leg.by{end}, ring, stand, pillar = leg.pillar, across = []}
  where
    h = site.h
    -- Once the player has the orb on GA, or their bhop back.
    soonest = max (ticksIn 0.24) (1 + length (takeWhile unready pull.states))
    unready p = if trick.opening == Regained then not p.bhopStored else Set.size p.collected < length pull.gates
    latest = length (if trick.opening == Regained then pull.states else takeWhile (any pulling . (.ga)) pull.states)

-- | A hop that hasn't come down yet: the pillar it needs, its flight, and from which tick on it can end.
data Leg = Leg {by :: Way, pillar :: [Obstacle], states :: [PlayerState], since :: Int}

-- | A bhop out of a glide, off the ground or off a pillar.
bounced :: Pull -> Way -> [PlayerState] -> Draw Leg
bounced pull way glide = do
  end <- if way.end == 1 then pure 1 else glideEnd h glide 0
  onGround <- chance 0.5
  high <- if onGround && top < 6 then pure 0 else within (max 1 (top - 5)) (max 1 (top - 1))
  hopped <- lift (flown (levelWith pull [] [] Nothing) pull.states way{end})
  (landing, spot) <- lift (landsOn high end hopped)
  let pillar = [obstacle poly | high > 0, Just poly <- [column 8 pull.yaw (harder 3 1.6 1.3 h) (withY high spot) high]]
      again = way{bhop = Just (end, landing - 2)}
  states <- lift (flown (levelWith pull [] pillar Nothing) pull.states again)
  guard (any (uncurry bhopped) (take 12 (drop (landing - 5) (zip states (drop 1 states)))))
  pure Leg{by = again, pillar, states, since = landing + 1}
  where
    h = pull.site.h
    top = highestOf glide

-- | When a glide ends that starts at a tick of a flight: some time after its peak. Long glides are no fun.
glideEnd :: Double -> [PlayerState] -> Int -> Draw Int
glideEnd h states since = (\r -> since + peakAt (drop since states) + 1 + ticksIn (r * r)) <$> within 0 (sqrt (harder 1 0.5 0.2 h))

-- | A plan with a gate across its flight that launches fail at which are off by more than they may be.
gated :: Pull -> Plan -> Draw Plan
gated pull plan
  -- A superjump comes down at about the same place whenever it launches, so it always needs one.
  | h < 0.3 && pull.trick.exit /= Upwards = pure plan
  | otherwise = do
      flights <- lift (flightsOf pull plan [])
      way <- lift (listToMaybe flights)
      let late = mapMaybe (\off -> flown (levelOf pull plan []) pull.states (later off plan.way)) [beyond pull.site, -beyond pull.site]
      attempts 12 $ do
        p <- oneOf (drop (maybe (ticksIn 0.15) ((+ 5) . snd) plan.way.bhop) way)
        over <- chance 0.5
        long <- within 0.5 1.5
        gate <- lift (gateAt over long (harder 0.1 0.08 0.04 h) (harder 3 2.4 0.25 h) flights p)
        let with = plan{across = [gate]}
        with <$ guard (not (any (any (opens gate)) late) && isJust (flightsOf pull with []))
  where
    h = pull.site.h

-- | A height, or the ground if it is about there.
floorAt :: Double -> Double
floorAt y = if y < 1 then 0 else y

-- | What a checkpoint stands on, if that isn't the ground: a slab on a pole, or a column with so many corners.
standFor :: Pull -> Double -> Vec -> Draw [Obstacle]
standFor pull wider ring = do
  corners <- oneOf [Nothing, Just 4, Just 6, Just 8]
  let wide = (circleAt pull.site.h ring).cpRadius + wider
      parts = case corners of
        Just n -> [column n pull.yaw wide ring ring.y]
        Nothing -> [column 8 pull.yaw wide ring 0.6, column 6 pull.yaw 0.7 (ring - V3 0 0.6 0) (ring.y - 0.6)]
  pure [obstacle part | ring.y > 0, Just part <- parts]
