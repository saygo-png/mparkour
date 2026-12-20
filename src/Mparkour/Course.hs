{- | The first course. Every solid is a record here; the renderer and the
physics are both built from these lists.

The course runs along -z from the start pad. The floor is lava.
-}
module Mparkour.Course (course) where

import Mparkour.Geometry
import Mparkour.Level

-- | A checkpoint pad: a 6 x 6 m slab whose top is at the given height.
pad :: Double -> Double -> Double -> (Material, Shape)
pad x top z = (Pad, Box (v3 x (top - 0.5) z) (v3 3 0.5 3) 0)

-- | The checkpoint sphere over a pad, and the spawn on it.
checkpointOn :: Double -> Double -> Double -> String -> Checkpoint
checkpointOn x top z hint =
  Checkpoint
    { cpCentre = v3 x (top + 1.5) z
    , cpRadius = 2.5
    , cpSpawn = v3 x top z
    , cpHint = hint
    }

course :: Level
course =
  mkLevel
    LevelSpec
      { specName = "Lava Run"
      , specSolids =
          [ -- The lava floor.
            (Lava, Box (v3 0 (-1) (-110)) (v3 1000 1 1000) 0)
          , pad 0 5 0
          , pad 0 5 (-34)
          , -- A wall in front of the third pad: superjump over it.
            (Stone, Box (v3 0 5 (-50)) (v3 4 5 0.5) 0)
          , pad 0 11 (-55)
          , -- Pillars beside the refresh orb.
            (Stone, Prism (v3 6 7 (-90)) 1.5 7 12)
          , (Stone, Prism (v3 (-6) 7 (-90)) 1.5 7 12)
          , pad 0 10 (-125)
          , pad 0 9 (-178)
          , -- A low roof over the last bot: slingshot out flat.
            (Stone, Box (v3 0 15 (-198)) (v3 5 0.5 4) 0)
          , pad 0 8 (-222)
          ]
      , specBots =
          [ v3 3 8 (-16)
          , v3 0 9 (-46)
          , v3 0 13 (-75)
          , v3 0 13 (-108)
          , v3 8 13 (-140)
          , v3 0 12 (-160)
          , v3 0 11 (-198)
          ]
      , specCheckpoints =
          [ checkpointOn 0 5 0 "Look at the bot and hold Shift to fly to it (GA). Press Space while flying to slingshot where you look; keep Space held to glide."
          , checkpointOn 0 5 (-34) "GA to the bot, then press C while flying to superjump over the wall."
          , checkpointOn 0 11 (-55) "Slingshot through the blue orb: it resets the GA cooldown, so you can GA to the next bot in the air."
          , checkpointOn 0 10 (-125) "The gold orb above the right bot opens the next checkpoint: GA to the bot and superjump into it."
          , checkpointOn 0 9 (-178) "The roof blocks a high slingshot: launch flat. Holding Space through a landing jumps again at once (bunnyhop)."
          , checkpointOn 0 8 (-222) "Finished! R runs it again."
          ]
      , specOrbs =
          [ Orb{orbCentre = v3 0 14 (-90), orbRadius = 1.2, orbKind = Refresh}
          , Orb{orbCentre = v3 8 17.5 (-140), orbRadius = 1.2, orbKind = RequiredFor 4}
          ]
      , specKillZones = []
      }
