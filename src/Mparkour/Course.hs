{- | The first course. Every solid is a record here; the renderer and the
physics are both built from these lists.

The course runs along -z over flat ground. Standing on the ground anywhere
outside a checkpoint circle sends you back to the last checkpoint, so you
cross from circle to circle through the air, on the bots. Every section
allows one GA; the third has a refresh orb that gives it back.
-}
module Mparkour.Course (course) where

import Mparkour.Geometry
import Mparkour.Level

-- | A checkpoint circle on the ground whose section allows one GA (the usual case).
checkpointAt :: Double -> Double -> String -> Checkpoint
checkpointAt x z hint = Checkpoint{cpCentre = v3 x 0 z, cpRadius = 3.5, cpGa = Uses 1, cpHint = hint}

course :: Level
course =
  mkLevel
    LevelSpec
      { specName = "Ground Run"
      , specSolids =
          [ -- The ground; its top is at y = 0.
            (Ground, Box (v3 0 (-0.5) (-110)) (v3 1000 0.5 1000) 0)
          , -- A wall before the third checkpoint: superjump over it.
            (Stone, Box (v3 0 2.75 (-50)) (v3 5 2.75 0.5) 0)
          , -- Pillars beside the refresh orb.
            (Stone, Prism (v3 6 5 (-90)) 1.5 5 12)
          , (Stone, Prism (v3 (-6) 5 (-90)) 1.5 5 12)
          , -- A low roof over the last bot: slingshot out flat.
            (Stone, Box (v3 0 8.5 (-180)) (v3 5 0.5 4) 0)
          ]
      , specBots =
          [ v3 2 4 (-16)
          , v3 0 4.5 (-44)
          , v3 0 5 (-75)
          , v3 0 6 (-108)
          , v3 6 5 (-140)
          , v3 0 4.5 (-180)
          ]
      , specCheckpoints =
          [ checkpointAt 0 0 "The ground outside the circles sends you back. Look at the bot and hold Shift to fly to it (GA). Press Space while flying to slingshot where you look; keep Space held to glide. One GA per section."
          , checkpointAt 0 (-34) "GA to the bot, then press C while flying to superjump over the wall."
          , checkpointAt 0 (-58) "Slingshot through the blue orb: it gives your GA back, so you can GA to the next bot in the air."
          , checkpointAt 0 (-125) "The purple orb above the right bot opens the next checkpoint: GA to the bot, superjump into it, then glide."
          , checkpointAt 0 (-160) "The roof blocks a high slingshot: launch flat. R takes you back to the last checkpoint."
          , checkpointAt 0 (-204) "Finished! Shift + F + E runs it again."
          ]
      , specOrbs =
          [ Orb{orbCentre = v3 0 7 (-91), orbRadius = 1.2, orbKind = Refresh}
          , Orb{orbCentre = v3 5 13 (-138), orbRadius = 1.5, orbKind = RequiredFor 4}
          ]
      , specKillZones = []
      }
