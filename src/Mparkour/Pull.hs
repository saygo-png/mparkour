{-# LANGUAGE DuplicateRecordFields #-}

-- | How a section starts: where it goes, and the GA to its crystal. Ways out of that GA are played in the sim.
module Mparkour.Pull where

import Control.Monad.State.Strict (lift)
import Data.Set qualified as Set
import Mparkour.Gate
import Mparkour.Geometry
import Mparkour.Level as Level
import Mparkour.Player
import Mparkour.Prelude hiding (look)
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Sim
import Mparkour.Track
import Mparkour.Ways

-- | How a section starts.
data Opening
  = -- | A GA from the checkpoint, maybe out of a crouch.
    From Start
  | -- | The player jumps off for an orb, which uses the bhop, and gets it back by touching the ground in GA.
    Regained
  | -- | A slingshot through an orb that gives a second GA in the air.
    Relayed
  deriving stock (Show, Eq)

-- | How the player gets out of the last GA.
data Exit = Forwards | Backwards | Downwards | Upwards | LetGo
  deriving stock (Show, Eq, Ord, Ix, Bounded)

-- | The techs that a section is made around.
data Trick = Trick {opening :: Opening, exit :: Exit, bhops :: Bool}
  deriving stock (Show, Eq)

-- | A section with its solids, and the way through it that it is made around.
data Stage = Stage
  { trick :: Trick
  , from :: Checkpoint
  , crystals :: [Vec]
  , orbs :: [Int -> Orb]
  -- ^ By the number of the section.
  , to :: Checkpoint
  , platform :: [Obstacle]
  -- ^ What its checkpoint stands on, if that isn't the ground.
  , blocks :: [Obstacle]
  -- ^ What is in the way.
  , red :: [Poly]
  -- ^ What kills.
  , route :: Route
  , flights :: [[Vec]]
  -- ^ Where the player is when they are off by as much as they may be.
  }

-- | Where the next section goes.
data Site = Site
  { recipe :: Recipe
  , h :: Double
  -- ^ How hard it is.
  , eased :: Double
  -- ^ How much more time than usual it leaves.
  , before :: [Stage]
  -- ^ The sections before it, the last one first.
  }

startOf :: Site -> Checkpoint
startOf site = maybe (circleAt (hardnessIn site.recipe site.recipe.easiest) 0) (.to) (listToMaybe site.before)

has :: Site -> Tech -> Bool
has site tech = Set.member tech site.recipe.allowed

-- | A GA to the last of some crystals.
data Pull = Pull
  { site :: Site
  , trick :: Trick
  , yaw :: Double
  -- ^ Where the section goes. The crystals are off to one side.
  , start :: Start
  , crystals :: [Vec]
  , orbs :: [Int -> Orb]
  , gates :: [Gate]
  -- ^ Across the GA.
  , around :: [Obstacle]
  -- ^ What was there before and could be in the way, and the ground.
  , states :: [PlayerState]
  -- ^ The player after each tick of it.
  }

pullOf :: Site -> Trick -> Draw Pull
pullOf site trick = do
  yaw <- (site.recipe.turns *) <$> upTo (harder 0.4 1.1 1.3 h)
  let around = ground : [o | s <- site.before, o <- s.platform <> s.blocks, isBeside 8 [from + far *^ dirOf yaw 0 | far <- [if trick.exit == Backwards then -20 else 0, 40]] o.poly]
      pulled start crystals orbs = played Pull{site, trick, yaw, start, crystals, orbs, gates = [], around, states = []}
      -- A crystal from a place, so far away and so much higher.
      crystalFrom place near far low high = do
        aside <- upTo (harder 0.3 0.8 1 h)
        distance <- within near far
        (\up' -> withY (max 0.9 (place.y + up')) (place + distance *^ dirOf (yaw + aside + (if trick.exit == Backwards then pi else 0)) 0)) <$> within low high
  case trick.opening of
    From start -> do
      crystal <-
        if
          | trick.exit == Downwards -> crystalFrom from 9 17 4 9
          | start == crouchGa -> crystalFrom from 8 17 2 4
          | otherwise -> crystalFrom from 8 20 2 7
      let pull = pulled start [crystal] []
      if h < 0.3 then pure pull else lift (gatedBy start pull)
    Regained -> do
      side <- within 1.8 4.5
      start <- Leap side (max 1 (ticksIn (((startOf site).cpRadius - 0.4) / runSpeed))) <$> oneOf [24 .. 34]
      -- Low enough for the end of GA to touch the ground.
      crystal <- crystalFrom (withY 0 from) 7 14 0.9 1.3
      -- Too high to walk into, and too far away to come back from.
      pure (pulled start [crystal] [orbTo 0.5 (from + ((startOf site).cpRadius + 2.8) *^ dirOf side 0 + V3 0 2.5 0)])
    Relayed -> do
      first <- crystalFrom from 7 12 3 6
      let pull = pulled plain [first] []
      launch <- oneOf [ticksIn 0.3 .. length pull.states]
      way <- (\pitch -> (wayOut pull launch (Sling pitch)){end = 1}) <$> within 0 0.7
      flight <- lift (flown (levelWith pull [] [] Nothing) pull.states way)
      caught <- oneOf [8 .. 22]
      later' <- (+ caught) <$> oneOf [4 .. 10]
      place <- lift (flight !? caught)
      again <- lift (flight !? later')
      second <- crystalFrom again.pos 6 13 (-2) 4
      let start = Relay launch way.heading (pitchOf way.move) (launch + later')
      pure (pulled start [first, second] [refreshOrb 0.8 (place.pos + V3 0 0.9 0)])
  where
    played pull = let level = levelWith pull [] [] Nothing in pull{states = gaFrom level (standingAt level 0) pull.start}
    -- With a gate across the middle of the GA that only this kind of GA gets through.
    gatedBy start pull = do
      p <- pull.states !? (length pull.states `div` 2)
      gate <- gateAt (start /= crouchGa) 0.3 0.2 1.2 [pull.states] p
      let gated = pull{gates = [gate]}
          -- They may still touch the orb when the bar gets them.
          passes other = not (null (drop 10 (dropWhile (null . (.collected)) (played gated{start = other}).states)))
      guard (not (any passes (filter (/= start) [plain, crouchGa, reverseCrouchGa])))
      pure (played gated)
    h = site.h
    from = (startOf site).cpCentre
    ground = maybe (error "no ground") obstacle (cuboid 0 (withY (-1) from) (V3 200 1 200))
    upTo most = within (-most) most

-- | A way out of a GA: a launch after so many ticks, and then a glide without an end.
wayOut :: Pull -> Int -> Move -> Way
wayOut pull after move = Way{start = pull.start, after, heading = pull.yaw + (if pull.trick.exit == Backwards then pi else 0), move, bhop = Nothing, end = maxBound}

-- * Playing it

-- | The section so far: what kills, what is solid, and the checkpoint at its end.
levelWith :: Pull -> [Poly] -> [Obstacle] -> Maybe Checkpoint -> Level
levelWith pull red solids to =
  emptyLevel
    { solids = map (Solid Ground . (.poly)) (solids <> pull.around)
    , killZones = red <> map (.bar) pull.gates <> concatMap (.red) pull.site.before
    , Level.crystals = crystalsOf 0 pull.crystals
    , Level.orbs = map ($ 0) (pull.orbs <> map orbOf pull.gates)
    , checkpoints = startOf pull.site : maybeToList to
    }

-- | The flight of a way out of a GA, if that lasts until the launch.
flown :: Level -> [PlayerState] -> Way -> Maybe [PlayerState]
flown level pulled way = flownOn level way <$> pulled !? (way.after - 1)

-- * Ways that are a bit off

-- | A way that is a bit off, as far as it must still work.
offsOf :: Site -> Way -> [Way]
offsOf site way = way : [later t way | slack > 0, t <- [-slack, slack]] <> [way{heading = way.heading + a} | a <- [-aim, aim]] <> [tilted a way | a <- [-aim, aim]]
  where
    slack = slackOf site
    aim = aimOf site

-- | How far off the aim may be. A way that works with twice as much room to aim is too easy.
aimOf :: Site -> Double
aimOf site = aimAt site.h / 3

slackOf :: Site -> Int
slackOf site = min (beyond site - 1) (slackAt site.h)

-- | By how many ticks a launch must be off to fail.
beyond :: Site -> Int
beyond site = tooFar site.eased site.h

later :: Int -> Way -> Way
later ticks way = way{after = way.after + ticks}

tilted :: Double -> Way -> Way
tilted by way = case way.move of
  Sling pitch -> way{move = Sling (pitch + by)}
  BackSling pitch -> way{move = BackSling (pitch + by)}
  _other -> way

-- * Flights

-- | How high a flight gets that starts upward.
highestOf :: [PlayerState] -> Double
highestOf flight = maybe 0 (.pos.y) (flight !? max 0 (peakAt flight - 1))

peakAt :: [PlayerState] -> Int
peakAt = length . takeWhile ((> 0) . (.vel.y))

-- | When and where a flight comes down through a height, after so many ticks.
landsOn :: Double -> Int -> [PlayerState] -> Maybe (Int, Vec)
landsOn high after flight = case break (\(_, p) -> p.pos.y < high + landingReach) (drop after (zip [0 ..] flight)) of
  (_ : _, (n, p) : _) | p.vel.y <= 0 -> Just (n, p.pos)
  -- The ground ends it.
  (before, []) | high <= 0 -> fmap (.pos) <$> listToMaybe (reverse before)
  _never -> Nothing
