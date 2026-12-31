-- | Gates across a flight, which only let a player through at the right height.
module Mparkour.Gate (Gate (..), orbOf, gateAt, opens) where

import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Player
import Mparkour.Prelude
import Mparkour.Track

-- | Something red to go over or under, and an orb in it that sticks out just as far as the player may be off. So a
-- player has to pass it at the right height, whatever they do.
data Gate = Gate {bar :: Poly, orb :: Vec}

orbOf :: Gate -> Int -> Orb
orbOf gate = orbTo size gate.orb

-- | How large its orb is.
size :: Double
size = 0.5

-- | A gate over or under a place of some flights. The bar goes so far to each side of there along the flight, and
-- leaves some room. There is none if the flights are too far apart.
gateAt :: Bool -> Double -> Double -> Double -> [[PlayerState]] -> PlayerState -> Maybe Gate
gateAt over long room most flights p = do
  guard (norm (horizontal p.vel) > 2 && high - low < most && low > 1.2)
  bar <- if over then part 0 low else part (high + standHeight) (high + standHeight + 1)
  pure Gate{bar, orb = withY (if over then high - size else low + standHeight + size) p.pos}
  where
    -- Where the feet can be at the orb. They have to miss all of the bar.
    low = foldl' min p.pos.y (near (if over then long + playerRadius else 0.15)) - room
    high = foldl' max p.pos.y (near (if over then 0.15 else long + playerRadius)) + room
    near far = [q.pos.y | flight <- flights, q <- flight, let off = q.pos - p.pos, abs (dot (normalize (horizontal p.vel)) off) < far, norm (horizontal off) < 4]
    part bottom top = cuboid (yawTo p.vel) (withY ((bottom + top) / 2) p.pos) (V3 1.5 ((top - bottom) / 2) long)

-- | Whether a player picks up the orb of a gate, and misses its bar.
opens :: Gate -> PlayerState -> Bool
opens gate p = norm (horizontal (p.pos - gate.orb)) < 0.3 && picksUp && (p.pos.y > gate.bar.polyMax.y || head' < gate.bar.polyMin.y)
  where
    picksUp = p.pos.y < gate.orb.y + size && head' > gate.orb.y - size
    head' = p.pos.y + standHeight
