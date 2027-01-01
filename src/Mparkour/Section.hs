-- | The sections of procedural maps. Each is made around a way that is played in the sim: the way comes first
-- ("Mparkour.Pull"), then the checkpoint where it ends and the gates on it ("Mparkour.Plan"), and then what else is
-- in the way of others.
module Mparkour.Section (Trick (..), Opening (..), Exit (..), tricksAt, Stage (..), Site (..), startOf, sectionAt) where

import Mparkour.Gate
import Mparkour.Level
import Mparkour.Plan
import Mparkour.Player
import Mparkour.Prelude hiding (look)
import Mparkour.Pull
import Mparkour.Recipe
import Mparkour.Scenery
import Mparkour.Track hiding (begun)
import Mparkour.Ways

-- | The tricks that a recipe allows.
tricksAt :: Site -> [Trick]
tricksAt site = [Trick{opening, exit, bhops} | opening <- openings, exit <- exits, bhops <- [False] <> [True | has site BunnyHop], opening /= Regained || bhops && exit == Forwards]
  where
    openings = map From (plain : [crouchGa | has site CrouchGa] <> [reverseCrouchGa | has site ReverseCrouchGa]) <> regained
    regained = [Regained | has site BunnyHop, has site Slingshot, site.h > 0.5]
    exits = if null launches then [LetGo] else launches
    launches = slings <> [Downwards | has site SlingDown] <> [Upwards | has site SuperJump] <> [LetGo | has site CancelGa]
    -- Turning around all the time would break the flow of infinite mode.
    slings = [Forwards | has site Slingshot] <> [Backwards | has site Slingshot, not (endless site.recipe)]

-- | A try for a section with a trick, if launches that are off by more than they may be fail there. With it come the
-- steps of a look for easier ways: whether there is one.
sectionAt :: Site -> Trick -> Draw (Stage, [Bool])
sectionAt site trick = do
  pull <- pullOf site trick
  guard (endsWell pull)
  plan <- attempts 6 (planOf pull)
  let to = circleAt site.h plan.ring
      gates = pull.gates <> plan.across
      red = map (.bar) gates
      -- Checkpoints that are well above another one may be closer.
      farEnough c = norm (horizontal (c.cpCentre - to.cpCentre)) > c.cpRadius + to.cpRadius + (if to.cpCentre.y > c.cpCentre.y + 3 then 3 else 6)
      safe c poly = distanceTo poly c.cpCentre > c.cpRadius
  guard (all farEnough circles)
  guard (all (\c -> all (safe c) red) (to : circles) && all (all (safe to) . (.red)) site.before)
  tried <- lift (flightsOf pull plan [])
  let ticksTaken = plan.way.after + sum (map length (take 1 tried))
  guard (ticksTaken < longest site)
  scenery <- sceneryFor pull plan circles tried
  guard (isExact pull plan scenery)
  let level = levelOf pull plan scenery
      blocks = plan.pillar <> scenery
      solid = plan.stand <> blocks
      started = startedFrom level (standingAt level 0) plan.way.start
      untilLaunch = map (.pos) . take plan.way.after
      isInTheWay s = any (touches 0 (solid <> map obstacle red)) s.flights
      hidesCrystal s = or [segmentHitsPoly eyes crystal o.poly | (eyes, crystal) <- sightsOf s.from.cpCentre s.crystal, o <- solid]
  -- The GA and the sections before are as they were.
  guard (untilLaunch (snd started) == untilLaunch pull.states)
  guard (not (any isInTheWay site.before || any hidesCrystal site.before))
  flights <- lift (flightsOf pull plan scenery)
  flight <- lift (listToMaybe flights)
  let route = routeOf plan.way started flight
      orbs = pull.orbs <> map orbOf gates
      stage = Stage{trick, from, crystal = pull.crystal, orbs, to, platform = plan.stand, blocks, red, route, flights = map (map (.pos)) (uncurry (<>) started : flights)}
  pure (stage, easierWays pull plan level)
  where
    from = startOf site
    circles = from : map (.from) site.before

-- | Whether a GA ends where it should: in the air, as the ground leaves no time to see why a late launch failed. But a
-- bhop is only regained on the ground.
endsWell :: Pull -> Bool
endsWell pull
  | pull.trick.opening == Regained = any (.grounded) pull.states
  | otherwise = maybe False ((> 0.3) . (.pos.y)) (viaNonEmpty last pull.states)

-- | Whether launches fail that are off by more than they may be.
isExact :: Pull -> Plan -> [Obstacle] -> Bool
isExact pull plan scenery = not (any (isJust . (arrives <=< flown level pull.states)) others)
  where
    level = levelOf pull plan scenery
    others = [later (side * off) plan.way | off <- [beyond pull.site .. length pull.states], side <- [-1, 1]]

-- | Whether there is an easier way to all orbs of a section, by when it launches: one with much more time than the way
-- should have, and more room to aim. This tries some launches of each kind that aim at the last orb.
easierWays :: Pull -> Plan -> Level -> [Bool]
easierWays pull plan level =
  [ any (\(moves, end) -> and [works after move end | after <- [middle, middle - much, middle + much], move <- moves]) launches
  | gate <- take 1 plan.across
  , start <- ordNub (plan.way.start : if leaps plan.way.start then [] else [plain, crouchGa, reverseCrouchGa])
  , let states = gaFrom level (standingAt level 0) start
        works after move end = fromMaybe False $ do
          p <- states !? (after - 1)
          let toOrb q = gate.orb - q.pos
              way = Way{start, after, heading = yawTo (toOrb p), move, bhop = Nothing, end}
          guard (length p.collected + 1 >= length level.orbs)
          pure (any ((== length level.orbs) . length . (.collected)) (takeWhile (\q -> dot (horizontal (toOrb q)) (horizontal (toOrb p)) > 0) (flownOn level way p)))
  , middle <- [2 * much, 4 * much .. length states]
  ]
  where
    -- A bhop that the player gets back should be needed.
    much = if pull.trick.opening == Regained then 1 else beyond pull.site + 3
    launches = [(moves, end) | end <- [ticksIn 0.2, ticksIn 0.4, maxBound], moves <- [Superjump 1] : [Cancel] : slings]
    slings = [[Sling pitch, Sling (pitch + 0.035)] | pitch <- [-1, -0.93 .. 1.4]]

-- | Random obstacles around the flights of a plan, that aren't in their way.
sceneryFor :: Pull -> Plan -> [Checkpoint] -> [[PlayerState]] -> Draw [Obstacle]
sceneryFor pull@Pull{site} plan circles tried = do
  look <- oneOf [Walls, Towers, Wings, Blocks, Beams]
  count <- floor . (* site.recipe.obstacles) <$> uncurry within (obstaclesAt site.h)
  groups <- replicateM (4 * count) (groupAt site.h look (map (map (.pos)) tried) =<< oneOf onWay) <|> pure []
  pure (concat (take count (filter harmless (map (map obstacle) groups))))
  where
    -- Where the player is on their way, and not just going up.
    onWay = [p | p <- concat (take 1 tried), norm (horizontal p.vel) > 3, all (\c -> norm (horizontal (p.pos - c.cpCentre)) > c.cpRadius + 1.5) (to : take 1 circles)]
    to = circleAt site.h plan.ring
    harmless new = not (null new) && all leavesRoom new && not (any (touches (roomAt site.h) new . map (.pos)) (pull.states : tried))
    leavesRoom o = all (`clearOf` o) (to : circles) && not (hides o) && all (\g -> distanceTo o.poly g.orb > 0.5) (pull.gates <> plan.across)
    hides o = any (\(eye, there) -> segmentHitsPoly eye there o.poly) sights
    -- What they look at, and where the next crystals can be.
    sights = sightsOf (startOf site).cpCentre pull.crystal <> [(eyes, eyes + 12 *^ dirOf (site.recipe.turns * a) b) | a <- [-1, 0, 1], b <- [0.2, 0.7]]
    eyes = plan.ring + V3 0 crouchHeight 0

-- | From where to where a player looks who starts a GA in a checkpoint, crouched or not.
sightsOf :: Vec -> Vec -> [(Vec, Vec)]
sightsOf middle crystal = [(middle + V3 0 (high - eyeBelowTop) 0, crystal) | high <- [standHeight, crouchHeight]]
