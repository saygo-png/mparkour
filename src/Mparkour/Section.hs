-- | The sections of procedural maps, of several kinds. Each is made around a way that is played in the
-- sim: the way comes first ("Mparkour.Pull"), then the checkpoint where it ends ("Mparkour.Plan"), and then what
-- is in the way of others.
module Mparkour.Section (Kind (..), kindsAt, Stage (..), Site (..), startOf, Theme, themeOf, Built (..), sectionsAt) where

import Control.Monad (replicateM, (<=<))
import Control.Monad.State.Strict (evalStateT, lift)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Plan
import Mparkour.Player
import Mparkour.Prelude hiding (look)
import Mparkour.Pull
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Track hiding (begun)
import Mparkour.Ways
import System.Random (StdGen, splitGen)

-- | A section, and the level with only it.
data Built = Built {stage :: Stage, alone :: Level}

-- | Some tries for a section of a kind. They have the same GA if it takes longer than the rest to work out.
sectionsAt :: Site -> Kind -> Theme -> StdGen -> [Maybe Built]
sectionsAt site kind theme gen = case mfilter ends (evalStateT (pullOf site kind theme) place) of
  Nothing -> [Nothing]
  Just pull -> map (evalStateT (finished kind pull =<< planOf kind pull)) (take tries (splits ways))
  where
    (place, ways) = splitGen gen
    -- A GA that ends on the ground leaves no time to see why a late launch failed. But only that regains a bhop.
    ends pull = leaps theme.opener == any (.grounded) pull.states && (leaps theme.opener || any ((> 0.3) . (.pos.y)) (take 1 (reverse pull.states)))
    tries = if kind `elem` [Open, Tower] then 8 else 1 :: Int

-- | The kinds that work there. From high up the player glides too far for some of them, and in the open there
-- is always an easier way when a section should be hard.
kindsAt :: Site -> [Kind] -> [Kind]
kindsAt site = filter $ \case
  Open -> site.h < 0.7 || not (climbs site.recipe)
  Tower -> hard && (high < 6 || not slings)
  Roof -> hard && slings && high < 7
  Ledge -> hard && slings && high < 8
  Fence -> hard && slings
  where
    hard = climbs site.recipe && site.h > 0.15
    high = (startOf site).cpCentre.y
    slings = has site Slingshot

themeOf :: Site -> Kind -> Draw Theme
themeOf site kind = do
  look <- oneOf [Walls, Towers, Wings, Blocks, Beams]
  -- Sections in a row mostly start differently.
  repeated <- chance 0.3
  crouched <- oneOf (filter (\o -> repeated || o `notElem` map (.route.way.start) (take 1 site.before)) openers) <|> pure plain
  leapt <- if kind == Roof && site.h > 0.5 && has site BunnyHop then chance 0.5 else pure False
  opener <- if leapt then Leap <$> within 1.8 4.5 <*> pure (max 1 (ticksIn ((from.cpRadius - 0.4) / runSpeed))) <*> (floor <$> within 24 34) else pure crouched
  launches <- oneOf techs <|> pure [Sling 0]
  bhops <- chance 0.3
  pure Theme{look, opener, launches, bhops = bhops && has site BunnyHop}
  where
    from = startOf site
    openers = plain : [crouchGa | has site CrouchGa] <> [reverseCrouchGa | has site ReverseCrouchGa]
    slings = map (Sling . (* (pi / 180)))
    superjumps = [map (Superjump . ticksIn) [0.5, 0.03, 0.9] | has site SuperJump]
    cancels = [[Cancel] | has site CancelGa]
    techs = case kind of
      Open -> [slings [0, 10, 20, 30, -10, 45] | has site Slingshot] <> superjumps <> [slings [-50, -40, -45, -60, -70] | has site SlingDown] <> cancels
      Tower -> [slings [70, 60, 45] | has site Slingshot] <> superjumps <> cancels
      Roof -> [slings [-10, -20, -30]]
      _behindWall -> [slings [-15, 5, 25, 45]]

-- | The section of a plan, if other launches don't work there.
finished :: Kind -> Pull -> Plan -> Draw Built
finished kind pull@Pull{site} plan = do
  guard (all (\c -> apart c > c.cpRadius + to.cpRadius + (if to.cpCentre.y > c.cpCentre.y + 3 then 3 else 8)) circles)
  guard (all (\c -> all (safe c) plan.red) circles && all (all (safe to) . (.red)) site.before)
  tried <- lift (flightsOf pull plan [])
  guard (plan.way.after + sum (map length (take 1 tried)) < longest)
  -- Obstacles can make an open section hard, but take long to find. The others have to be hard without.
  guard (kind == Open || isExact pull plan [] (site.beyond + 2))
  scenery <- sceneryFor kind pull plan circles tried
  guard (isExact pull plan scenery (length plan.pulls))
  let level = levelOf pull plan scenery
      blocks = plan.needed <> scenery
  -- The GA and the sections before are as they were.
  let started = startedFrom level (standingAt level 0) plan.way.start
  guard (map (.pos) (take plan.way.after (snd started)) == map (.pos) (take plan.way.after plan.pulls))
  guard (not (any (any (touches 0 (plan.stand <> blocks <> map obstacle plan.red)) . (.flights)) site.before))
  flights <- lift (flightsOf pull plan scenery)
  flight <- lift (listToMaybe flights)
  pure
    Built
      { alone = level
      , stage = Stage{kind, from, crystal = pull.target, orbs = orbsOf from pull.theme.opener, to, platform = plan.stand, blocks, red = plan.red, route = routeOf plan.way started flight, flights = map (map (.pos)) (uncurry (<>) started : flights)}
      }
  where
    from = startOf site
    to = circleAt site.h plan.ring
    circles = from : map (.from) site.before
    apart c = norm (horizontal (c.cpCentre - to.cpCentre))
    safe c poly = distanceTo poly c.cpCentre > c.cpRadius

-- | Whether launches fail that are off by more than they may be, up to so many ticks.
isExact :: Pull -> Plan -> [Obstacle] -> Int -> Bool
isExact pull plan scenery furthest = not (any (isJust . (arrives <=< flown level plan.pulls)) others)
  where
    level = levelOf pull plan scenery
    others = [way | off <- [pull.site.beyond .. furthest], side <- [-1, 1], let late = later (side * off) plan.way, way <- late : filter (/= late) [plan.goOn late]]

-- | Random obstacles around the flights of a plan, that aren't in their way.
sceneryFor :: Kind -> Pull -> Plan -> [Checkpoint] -> [[PlayerState]] -> Draw [Obstacle]
sceneryFor kind pull@Pull{site} plan circles tried = do
  count <- floor . (* site.recipe.obstacles) <$> if kind == Open then within (harder 2 3 4 site.h - 0.3) (harder 2 3 4 site.h + 0.9) else within 0 3
  gates <- replicateM (4 * count) (gate site.h (kind /= Open) pull.theme.look (map (map (.pos)) tried) =<< oneOf onWay) <|> pure []
  let kept = take count (filter harmless (map (map obstacle) gates))
  guard (kind /= Open || length kept >= min 2 (count `div` 2))
  pure (concat kept)
  where
    -- Where the player is on their way, and not just going up.
    onWay = [p | p <- concat (take 1 tried), norm (horizontal p.vel) > 3, all (\c -> norm (horizontal (p.pos - c.cpCentre)) > c.cpRadius + 1.5) (to : take 1 circles)]
    to = circleAt site.h plan.ring
    harmless new = not (null new) && all leavesRoom new && not (any (touches (roomAt site.h) new . map (.pos)) (plan.pulls : tried))
    leavesRoom o = all (`clearOf` o) (to : circles) && not (any (\(eyes, there) -> segmentHitsPoly eyes there o.poly) sights)
    -- From where they look at the crystal, crouched or not, and at where the next ones can be.
    sights = [(eyePos eyes, pull.target) | eyes <- [standing, standing{height = crouchHeight}]] <> [(eyes, eyes + 12 *^ dirOf (site.recipe.turns * a) b) | let eyes = plan.ring + V3 0 crouchHeight 0, a <- [-1, 0, 1], b <- [0.2, 0.7]]
    standing = standingAt (levelWith pull [] [] Nothing) 0
