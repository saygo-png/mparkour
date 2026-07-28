{- | The first course. Every solid is a record here; the renderer and the
physics are both built from these lists.

The course runs along -z over flat ground. Standing on the ground anywhere
outside a checkpoint circle sends you back to the last checkpoint, so you
cross from circle to circle through the air, on the crystals. The obstacles are
ground too: standing on top of one sends you back as well. Every section
allows one GA; the third has a refresh orb that gives it back.
-}
module Mparkour.Course (course) where

import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math

-- | A checkpoint circle on the ground whose section allows one GA (the usual case).
checkpointAt :: Double -> Double -> String -> Checkpoint
checkpointAt x z hint = Checkpoint{cpCentre = V3 x 0 z, cpRadius = 2.8, cpGa = Uses 1, cpHint = hint}

course :: Level
course =
  Level
    { levelName = "Ground Run"
    , solids =
        map
          (uncurry solid)
          [ -- The ground; its top is at y = 0.
            (Ground, Box (V3 0 (-0.5) (-110)) (V3 1000 0.5 1000) 0)
          , -- A wall before the third checkpoint: superjump over it.
            (Ground, Box (V3 0 2.75 (-50)) (V3 5 2.75 0.5) 0)
          , -- Pillars beside the refresh orb.
            (Ground, Prism (V3 6 5 (-90)) 1.5 5 12)
          , (Ground, Prism (V3 (-6) 5 (-90)) 1.5 5 12)
          , -- A low roof over the last crystal: slingshot out flat.
            (Ground, Box (V3 0 8.5 (-180)) (V3 5 0.5 4) 0)
          ]
    , crystals =
        map
          Crystal
          [ V3 2 4 (-16)
          , V3 0 4.5 (-44)
          , V3 0 5 (-75)
          , V3 0 6 (-108)
          , V3 6 5 (-140)
          , V3 0 4.5 (-180)
          ]
    , checkpoints =
        [ checkpointAt 0 0 "Look at the crystal and hold Shift to fly to it (GA). Press Space while flying to slingshot where you are looking. Keep Space held to glide. You only have one GA per checkpoint."
        , checkpointAt 0 (-34) mempty
        , checkpointAt 0 (-58) "Slingshot through the blue orb to refresh GA. Then GA to the next crystal while in the air."
        , checkpointAt 0 (-125) "Fly into the purple orb to open the checkpoint. GA to the crystal, superjump into the orb, then glide."
        , checkpointAt 0 (-160) mempty
        , checkpointAt 0 (-204) mempty
        ]
    , orbs =
        [ Orb{orbCentre = V3 0 7 (-91), orbRadius = 1.2, orbKind = Refresh}
        , Orb{orbCentre = V3 5 13 (-138), orbRadius = 1.5, orbKind = RequiredFor 4}
        ]
    , killZones = []
    , gaCurve = defaultGaCurve
    }
