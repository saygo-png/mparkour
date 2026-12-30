-- | How a section starts: where it goes, and the GA to its crystal. Ways out of that GA are played in the sim.
module Mparkour.Pull where

import Data.Set qualified as Set
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Player
import Mparkour.Prelude hiding (look)
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Sim
import Mparkour.Track
import Mparkour.Ways

-- | What makes a section hard.
data Kind
  = -- | Obstacles around a flight under the open sky.
    Open
  | -- | A top as high as a launch gets.
    Tower
  | -- | A checkpoint as far as a slingshot gets under a low roof.
    Roof
  | -- | A wall that hangs down, and right behind it a red block as high as a slingshot from under the wall gets.
    Fence
  | -- | The same with a platform instead of the block.
    Ledge
  deriving stock (Show, Eq)

-- | A section with its solids, and the way through it that it is made around.
data Stage = Stage
  { kind :: Kind
  , from :: Checkpoint
  , crystal :: Vec
  , orbs :: [Vec]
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
  , beyond :: Int
  -- ^ By how many ticks a launch must be off to fail.
  , before :: [Stage]
  -- ^ The sections before it, the last one first.
  }

startOf :: Site -> Checkpoint
startOf site = maybe (circleAt (hardnessIn site.recipe site.recipe.easiest) 0) (.to) (listToMaybe site.before)

has :: Site -> Tech -> Bool
has site tech = Set.member tech site.recipe.allowed

-- | What several tries for a section have in common. Some looks and techs fit in less often than others, so
-- they need more tries.
data Theme = Theme {look :: Look, opener :: Start, launches :: [Move], bhops :: Bool}

-- | A GA to a crystal.
data Pull = Pull
  { site :: Site
  , theme :: Theme
  , yaw :: Double
  -- ^ Where the section goes. The crystal is off to one side.
  , target :: Vec
  , around :: [Obstacle]
  -- ^ What was there before and could be in the way, and the ground.
  , states :: [PlayerState]
  -- ^ The player after each tick of it.
  }

-- | Which orbs a section has that starts like this: one beside its checkpoint that is too high to walk into, and
-- too far away to come back from. So the player has used the bhop, and only gets it back by touching the
-- ground in GA.
orbsOf :: Checkpoint -> Start -> [Vec]
orbsOf from = \case
  Leap side _ _ -> [from.cpCentre + (from.cpRadius + 2.8) *^ dirOf side 0 + V3 0 2.5 0]
  _crouched -> []

pullOf :: Site -> Kind -> Theme -> Draw Pull
pullOf site kind theme = do
  yaw <- (site.recipe.turns *) <$> upTo (harder 0.4 1.1 1.3 h)
  aside <- upTo (if kind == Open then harder 0.3 1.1 1.4 h else 0.6)
  high <-
    if
      -- Low enough for the end of GA to touch the ground.
      | Leap{} <- theme.opener -> subtract from.y <$> within 0.9 1.3
      | kind == Roof -> subtract from.y <$> within 1 5
      | kind `elem` [Fence, Ledge] -> within 2 6
      | any steep theme.launches -> within 4 12
      | theme.opener == crouchGa -> within 1.2 3
      | otherwise -> within 2 7
  let around = ground : [o | s <- site.before, o <- s.platform <> s.blocks, isBeside 8 [from, from + 40 *^ dirOf yaw 0] o.poly]
      to distance = pull{states = pulledPast pull [] []}
        where
          pull = Pull{site, theme, yaw, target = from + distance *^ dirOf (yaw + aside) 0 + withY high 0, around, states = []}
  case kind of
    Open -> to <$> within 11 (harder 17 22 26 h)
    Tower -> do
      -- GA is over about when launches have their full speed, so that each tick before is worse.
      wanted <- floor <$> within (0.6 * fromIntegral charged) (fromIntegral charged + harder 3 2 0 h)
      pure (to (shortest ((>= wanted) . length . (.states) . to) gaMinRange 15))
    _farthest -> to <$> within 5 13
  where
    h = site.h
    from = (startOf site).cpCentre
    ground = maybe (error "no ground") obstacle (cuboid 0 (withY (-1) from) (V3 200 1 200))
    upTo most = within (-most) most
    -- About the shortest distance between two that is enough.
    shortest enough near far
      | far - near < 0.1 = far
      | enough middle = shortest enough near middle
      | otherwise = shortest enough middle far
      where
        middle = (near + far) / 2

steep :: Move -> Bool
steep = \case
  Sling pitch -> pitch < -0.6
  _other -> False

-- | A way out of a GA: a launch after so many ticks, and then a glide without an end.
wayOut :: Pull -> Int -> Move -> Way
wayOut pull after move = Way{start = pull.theme.opener, after, heading = pull.yaw, move, bhop = Nothing, end = maxBound}

-- * Playing it

-- | The section so far: what kills, what is solid, and the checkpoint at its end.
levelWith :: Pull -> [Poly] -> [Obstacle] -> Maybe Checkpoint -> Level
levelWith pull red solids to =
  emptyLevel
    { solids = map (Solid Ground . (.poly)) (solids <> pull.around)
    , killZones = red <> concatMap (.red) pull.site.before
    , crystals = [Crystal pull.target (Turn 0 0)]
    , orbs = map (orbTo 1) (orbsOf (startOf pull.site) pull.theme.opener)
    , checkpoints = startOf pull.site : maybeToList to
    }

-- | The same GA past some more solids and red.
pulledPast :: Pull -> [Poly] -> [Obstacle] -> [PlayerState]
pulledPast pull red solids = gaFrom level (standingAt level 0) pull.theme.opener
  where
    level = levelWith pull red solids Nothing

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
slackOf site = min (site.beyond - 1) (slackAt site.h)

later :: Int -> Way -> Way
later ticks way = way{after = way.after + ticks}

tilted :: Double -> Way -> Way
tilted by way = case way.move of
  Sling pitch -> way{move = Sling (pitch + by)}
  _other -> way

-- * Flights

-- | How high a launch out of a GA gets.
reached :: Move -> PlayerState -> Double
reached move p = p.pos.y + rise * rise / (2 * gravity)
  where
    rise = v.y + gravity * tickDt / 2
    v = launchVelocity (chargeOf (maybe 0 (.gaTime) p.ga)) (case move of Sling pitch -> dirOf 0 pitch; _other -> up)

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
