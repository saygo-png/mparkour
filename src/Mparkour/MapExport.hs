-- | Writes procedural maps as courses for TrenchBroom, so that "Mparkour.MapFile" reads the same course again.
module Mparkour.MapExport (exportMap) where

import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Procedural
import Mparkour.Track (Obstacle (..), column)

-- | The @.map@ file of a level that is made of these sections. Each gets a layer with all that is in it. The ground
-- has another one, which is locked.
exportMap :: Level -> [Stage] -> Text
exportMap level stages =
  unlines $
    ["// Game: mparkour", "// Format: Standard"]
      <> entity "worldspawn" [("name", level.levelName)] []
      <> layer 1 "ground" [("_tb_layer_locked", "1")] [s.poly | s <- level.solids, s.poly.polyMax.y < 0.01]
      <> concat (zipWith section [0 ..] level.checkpoints)
  where
    section n c =
      layer number ("section " <> show (n + 1)) [] (map (.poly) (under <> walls))
        <> inside "checkpoint" [("ga", usesOf c.cpGa)] (cylinder "checkpoint" c.cpCentre c.cpRadius 0.25)
        <> concat [inside "crystal" [("origin", position k.crystalPos), ("orbs", show k.crystalTurn.turnOrbs)] [] | k <- level.crystals, k.crystalTurn.turnCheckpoint == n]
        <> concat [inside (kindOf o) [] (cylinder "orb" (o.orbCentre - o.orbRadius *^ up) o.orbRadius (2 * o.orbRadius)) | o <- level.orbs, o.orbSection == n]
        <> concatMap (inside "trigger_kill" [] . brush "kill") (concatMap (.red) (stages !? n))
      where
        number = n + 2
        inside kind keys = entity kind (("_tb_layer", show number) : keys)
        -- The platform of a checkpoint was made with the section that ends there.
        under = concatMap (.platform) (stages !? (n - 1))
        walls = concatMap (.blocks) (stages !? n)
    usesOf = \case
      Uses n -> show n
      Unlimited -> "unlimited"
    kindOf o = if o.orbKind == Refresh then "orb_refresh" else "orb_required"

    layer :: Int -> Text -> [(Text, Text)] -> [Poly] -> [Text]
    layer number name keys solids = entity "func_group" (tags <> keys) (concatMap (brush "ground") solids)
      where
        tags = [("_tb_type", "_tb_layer"), ("_tb_name", name), ("_tb_id", show number), ("_tb_layer_sort_index", show number)]

    -- An upright one, from the middle of its bottom.
    cylinder texture bottom wide tall = maybe [] (brush texture) (column 16 0 wide (bottom + tall *^ up) tall)

    -- Three corners of each face say where it is, clockwise from outside.
    brush texture poly = ["{"] <> [unwords (concatMap corner [a, c, b] <> ["mparkour/" <> texture, "0 0 0 1 1"]) | a : b : c : _ <- polyFaces poly] <> ["}"]
    corner p = ["(", position p, ")"]
    position p = unwords (map (decimals 6) [x, -z, y])
      where
        V3 x y z = 32 *^ (p - middle)
    -- TrenchBroom's space ends 1 km from its middle, so the course goes there. It moves by whole lines of the grid.
    middle = V3 (halfway (lo.x + hi.x)) 0 (halfway (lo.z + hi.z))
    halfway both = 2 * fromInteger (round (both / 4))
    (lo, hi) = boxOf (map (.cpCentre) level.checkpoints)

-- | An entity with its class, its other keys, and the lines of its brushes.
entity :: Text -> [(Text, Text)] -> [Text] -> [Text]
entity kind keys brushes = ["{"] <> ["\"" <> k <> "\" \"" <> v <> "\"" | (k, v) <- ("classname", kind) : keys] <> brushes <> ["}"]
