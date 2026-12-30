{-# LANGUAGE MultilineStrings #-}

-- | Draws the level with three.js, from the polygons the physics collides with.
module Render (Scene3D, Frame (..), Ghost (..), Preview (..), setup, close, draw, previewSize, picture) where

import Control.Monad (filterM, mplus, (<=<))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Miso.CSS.Color (rgba, white)
import Miso.Canvas qualified as Canvas
import Miso.FFI qualified
import Mparkour.Level
import Mparkour.Player (Ga (..), PlayerState (..))
import Mparkour.Scheme
import Mparkour.Ways (Route (..))
import Shading
import Storage (Options (..))
import System.Random (mkStdGen, randomRs, uniformR)
import Three
import Web

data Scene3D = Scene3D
  { renderer :: JSVal
  , scene :: Object
  , camera :: Object
  , colour :: Role -> Colour
  , rainfall :: Rain
  , drawn :: IORef Drawn
  }

-- | What there is with every map.
data Props = Props
  { wand :: Wand
  , held :: Held
  , halo :: Object
  -- ^ The glow of the targeted crystal.
  , bhopWave :: Wave
  , checkpointWaves :: [Wave]
  , sky :: Object
  -- ^ The stars. They stay around the eye, so they seem endlessly far.
  , starPaint :: Paint
  }

-- | What the last frame drew.
data Drawn = Drawn
  { window :: (Int, Int)
  , lens :: Double
  -- ^ The FOV.
  , paints :: Maybe Paints
  -- ^ Once a map or a preview has been drawn.
  , album :: Maybe Album
  -- ^ Once a preview has been drawn.
  , props :: Maybe Props
  -- ^ Once all previews have been drawn, or a map has been picked.
  , levelView :: Maybe LevelView
  , wayView :: (Maybe Route, Object)
  -- ^ The way that is drawn.
  , ghosts :: [GhostView]
  , dropsDue :: [Int]
  -- ^ The raindrops that still have to be sent to the GPU.
  , motion :: Motion
  }

data Frame = Frame
  { level :: Level
  , levelNumber :: Int
  -- ^ Changes when a new level replaces the old one, but not when solids, crystals and
  -- checkpoints are added to the ends of the level's lists.
  , picked :: Bool
  -- ^ Whether the player has picked a map. Until then, only the rain shows.
  , player :: PlayerState
  , options :: Options
  , eye :: Vec
  , view :: Quaternion
  , crystals :: [Vec]
  -- ^ The active ones.
  , target :: Maybe Vec
  -- ^ Where GA is flying, or would.
  , bhop :: Maybe (Double, Double)
  -- ^ The height of the ground at the last bhop, and the seconds since.
  , others :: [Ghost]
  , way :: Maybe Route
  -- ^ To the next checkpoint, for the player to follow.
  }

-- | Puts a new canvas into an element. Nothing without WebGL 2.
setup :: (Role -> Colour) -> JSVal -> IO (Maybe Scene3D)
setup colour parent = do
  renderer <- call (jsg "window") "takeRenderer" ()
  missing <- isNull renderer
  if missing then pure Nothing else Just <$> setupWith colour parent renderer

setupWith :: (Role -> Colour) -> JSVal -> JSVal -> IO Scene3D
setupWith colour parent renderer = do
  call_ parent "append" [renderer ! "domElement"]
  (scene, camera) <- foggy colour
  rainfall <- makeRain (blend 0.5 (colour Blue) (colour Fg))
  mapM_ (add scene) [camera, rainfall.drops]
  compile renderer scene camera scene
  time <- Miso.FFI.now
  noWay <- new "Group" ()
  drawn <- newIORef Drawn{window = (0, 0), lens = 0, paints = Nothing, album = Nothing, props = Nothing, levelView = Nothing, wayView = (Nothing, noWay), ghosts = [], dropsDue = [], motion = motionless (time / 1000)}
  pure Scene3D{renderer, scene, camera, colour, rainfall, drawn}

-- | An empty scene and its camera.
foggy :: (Role -> Colour) -> IO (Object, Object)
foggy colour = do
  scene <- new "Scene" ()
  setField scene "background" =<< new "Color" [colour Bg]
  setField scene "fog" =<< new "Fog" (colour Bg, fogNear, fogFar)
  (scene,) <$> new "PerspectiveCamera" (1 :: Double, 1 :: Double, 0.05 :: Double, fogFar)

makeProps :: Scene3D -> IO Props
makeProps Scene3D{renderer, scene, camera, colour} = do
  (sky, starPaint) <- makeStars (colour Fg)
  wand <- makeWand colour
  -- A unit open cylinder, stretched each frame.
  cylinder <- new "CylinderGeometry" (1 :: Double, 1 :: Double, 1 :: Double, 10 :: Int, 1 :: Int, True)
  beam <- newMesh cylinder =<< sheer (colour Yellow) ["opacity" := (0.8 :: Double), "depthWrite" := True] -- Not under what is merged behind it.
  setField beam "frustumCulled" False
  halo <- glowSprite (colour Yellow)
  bhopWave <- makeWave (colour Green)
  checkpointWaves <- mapM (makeWave . colour) [Green, Gray]
  (stick, _) <- wand.another False
  (grayStick, _) <- wand.another True
  leaf <- makeLeaf (colour Green)
  -- Never shown: for the shaders of what flies when it dissolves.
  flying <- newMesh cylinder =<< scattering (colour Gray) []
  let (onCamera, inScene) = ([stick, grayStick], [flying, sky, beam, halo, leaf.blade] ++ map fst (bhopWave : checkpointWaves))
  mapM_ (add camera) onCamera
  mapM_ (add scene) inScene
  mapM_ (`place` Nothing) (onCamera ++ inScene)
  compile renderer scene camera scene
  pure Props{wand, held = Held{..}, halo, bhopWave, checkpointWaves, sky, starPaint}

-- | Frees the GPU's memory when the canvas is gone.
close :: Scene3D -> IO ()
close s = call_ s.renderer "forceContextLoss" ()

-- * Levels

-- | What the meshes of all levels share.
data Paints = Paints
  { colour :: Role -> Colour
  , surfaces :: [(Material, Face -> Bool, Paint)]
  -- ^ What paints which faces of the solids.
  , killZone :: Paint
  , crystalShape :: Geometry
  , hole :: Int -> Texture
  -- ^ In the green circle of a checkpoint, by its number: it is stretched to clear the circle.
  -- Checkpoints take turns with two, as the next one is still whole.
  , wallFade :: Texture
  }

makePaints :: (Role -> Colour) -> IO Paints
makePaints colour = do
  let gridded shade (line, wideLine) = do
        paint <- basic shade []
        paint <$ (setField paint "defines" =<< object ["USE_UV" := True, "GRID_LINE" := glslColour line, "GRID_STRONG_LINE" := glslColour wideLine])
      isFloor face = face.fNormal.y >= walkableNormalY
      -- The colours closest to the walls', for little contrast.
      onWalls = case sortOn (\c -> norm (channels c - channels (colour Wall))) (delete (colour Wall) (map colour [Bg, Bg1, Bg2, Bg3])) of
        line : wideLine : _ -> (line, wideLine)
        _few -> (colour Wall, colour Wall)
  ground <- gridded (blend 0.5 (colour Bg) (colour Bg1)) (colour Bg1, colour Bg2)
  wall <- gridded (colour Wall) onWalls
  slippery <- basic (colour Slick) []
  killZone <- merging (colour Red) ["opacity" := (0.35 :: Double)]
  crystalShape <- new "OctahedronGeometry" [1 :: Double]
  call_ crystalShape "scale" (0.45 :: Double, 0.75 :: Double, 0.45 :: Double)
  evenHole <- radialMask 256 [(0.7, 0), (0.95, 1)]
  oddHole <- copyOf evenHole
  wallFade <- linearMask [(0, 0.1), (1, 1)]
  mapM_ keep [ground, wall, slippery, killZone]
  keep crystalShape
  let surfaces = [(Ground, isFloor, ground), (Ground, not . isFloor, wall), (Slippery, const True, slippery)]
      hole number = if even number then evenHole else oddHole
  pure Paints{..}

-- | What is drawn of one level.
data LevelView = LevelView
  { shown :: Int
  , built :: Level
  -- ^ What there are meshes of: an infinite level grows.
  , meshes :: Object
  , dissolves :: [Dissolve]
  , presences :: [Presence]
  -- ^ Of those.
  , settled :: Maybe (Int, Set Int, [Vec], Maybe Vec, Maybe Double)
  -- ^ They don't change while the checkpoint, the orbs picked up, the active crystals, the
  -- target and the time since GA started are these. Nothing while something comes or goes.
  , reached :: (Int, Double)
  -- ^ The checkpoint the player is at, and when they reached it.
  }

-- | The view of the frame's level: the one there is, with more for what was added to the
-- level, or a new one for a new level.
levelFor :: Object -> Paints -> Frame -> Maybe LevelView -> IO LevelView
levelFor scene paints f = \case
  Just v | v.shown == f.levelNumber -> do
    -- One checkpoint a frame, as each takes a while.
    let level = f.level{checkpoints = take (length v.built.checkpoints + 1) f.level.checkpoints}
        added :: (Level -> [a]) -> [a]
        added things = drop (length (things v.built)) (things level)
        extra = emptyLevel{solids = added (.solids), killZones = added (.killZones), crystals = added (.crystals), checkpoints = added (.checkpoints), orbs = added (.orbs)}
    if null extra.solids && null extra.checkpoints
      then pure v
      else do
        (group, more) <- buildLevel (const True) paints v.built extra
        add v.meshes group
        pure v{built = level, dissolves = v.dissolves ++ more, presences = v.presences ++ map (const gone) more, settled = Nothing}
  old -> do
    -- With the checkpoints that show.
    let level = f.level{checkpoints = take (f.player.checkpoint + 3) f.level.checkpoints}
    (meshes, dissolves) <- buildLevel (const True) paints emptyLevel level
    add scene meshes
    -- Only now, so that three.js keeps the shaders that both use.
    forM_ old (dispose . (.meshes))
    pure LevelView{shown = f.levelNumber, built = level, meshes, dissolves, presences = map (const gone) dissolves, settled = Nothing, reached = (f.player.checkpoint, -1000)}

-- | The way that the frame shows: a thin line, yellow while GA pulls, orange after the launch and
-- green after a bhop, with a crystal where each starts.
wayFor :: Scene3D -> Frame -> (Maybe Route, Object) -> IO (Maybe Route, Object)
wayFor s f (was, old)
  | was == f.way = pure (was, old)
  | otherwise = do
      dispose old
      group <- new "Group" ()
      forM_ (zip3 [Yellow, Orange, Green] [0 :: Int ..] (maybe [] (.trail) f.way)) $ \(role, i, points) -> do
        paint <- merging (s.colour role) ["opacity" := (0.8 :: Double), "side" := doubleSide]
        setField paint "defines" =<< object ["FADES_NEAR" := True]
        let joints = thinned points
        addMerged group 2 paint =<< polygons (concat (zipWith (rod 0.03) joints (drop 1 joints)) ++ concat [gem 0.2 p | i > 0, p <- take 1 points])
      add s.scene group
      pure (f.way, group)
  where
    -- No joints closer together than this.
    thinned = \case
      a : b : rest@(_ : _) | norm (b - a) < 0.4 -> thinned (a : rest)
      a : rest -> a : thinned rest
      [] -> []

-- | The sides of a line this wide between two points, and an octahedron around one.
rod :: Double -> Vec -> Vec -> [[Vec]]
rod wide a b = [[a + p, b + p, b + q, a + q] | (p, q) <- zip corners (drop 1 corners ++ corners)]
  where
    side = wide *^ normOr (V3 1 0 0) (cross (b - a) up)
    above = wide *^ normOr up (cross side (b - a))
    corners = [side, above, negate side, negate above]

gem :: Double -> Vec -> [[Vec]]
gem size p = [[p + size *^ V3 x 0 0, p + size *^ V3 0 0 z, p + size *^ V3 0 y 0] | x <- [-1, 1], y <- [-1.6, 1.6], z <- [-1, 1]]

-- | The meshes of a level, or of what was added to one that is already there, and which
-- of them come and go. Of those, it makes only the ones that are needed, by when they are 'wanted'.
buildLevel :: ((Frame -> Double -> Double) -> Bool) -> Paints -> Level -> Level -> IO (Object, [Dissolve])
buildLevel needed paints before level = do
  group <- new "Group" ()
  let dissolving' makePaint shape middle wanted = sequence [dissolving group makePaint shape middle wanted | needed wanted]
      shapes with faces = unless (null faces) $ with =<< polygons (map (.fVerts) faces)
  forM_ paints.surfaces $ \(material, has, paint) ->
    shapes (add group <=< (`newMesh` paint)) [face | s <- level.solids, s.material == material, face <- s.poly.pFaces, has face]
  -- After the ways, which would be hidden behind them.
  shapes (addMerged group 4 paints.killZone) (concatMap (.pFaces) level.killZones)
  orbs <- zipWithM (makeOrb paints dissolving') [length before.orbs ..] level.orbs
  crystals <- mapM (makeCrystal paints dissolving') level.crystals
  checkpoints <- zipWithM (makeCheckpoint paints dissolving') [length before.checkpoints ..] level.checkpoints
  pure (group, concat orbs ++ concat crystals ++ concat checkpoints)

-- | Adds a mesh that comes and goes to a group: with its paint, its shape, its middle and when it
-- is there ('wanted').
dissolving :: Object -> IO Paint -> Geometry -> Vec -> (Frame -> Double -> Double) -> IO Dissolve
dissolving group makePaint shape middle wanted = do
  paint <- makePaint
  mesh <- newMesh shape paint
  place mesh Nothing
  add group mesh
  pure Dissolve{mesh, paint, middle, wanted, spread = 1.2, flying = 1, rate = 1}

-- | 'dissolving' in a level's group, for what is needed.
type Dissolving = IO Paint -> Geometry -> Vec -> (Frame -> Double -> Double) -> IO [Dissolve]

-- | For 'wanted': all there while something is so.
while :: (Frame -> Bool) -> Frame -> Double -> Double
while holds f _ = if holds f then 1 else 0

-- | What is on the way to a checkpoint that is hidden is hidden too.
onTheWay :: Int -> Frame -> Bool
onTheWay section f = section <= f.player.checkpoint + 1

-- | The orb of a number in the level's list.
makeOrb :: Paints -> Dissolving -> Int -> Orb -> IO [Dissolve]
makeOrb paints dissolves i o = do
  shape <- new "SphereGeometry" (o.orbRadius, 32 :: Int, 20 :: Int)
  orbs <- dissolves (scattering (paints.colour (if o.orbKind == Refresh then Blue else Purple)) []) shape o.orbCentre $ while (\f -> onTheWay o.orbSection f && Set.notMember i f.player.collected)
  -- The player is inside it, and has to see where to go next.
  pure [orb{flying = 0.3} | orb <- orbs]

-- | One place of the crystal: gray, and yellow while it is there.
makeCrystal :: Paints -> Dissolving -> Crystal -> IO [Dissolve]
makeCrystal paints dissolves c = do
  gray <- crystal Gray (onTheWay c.crystalTurn.turnCheckpoint)
  -- It covers the gray one.
  yellow <- crystal Yellow (\f -> c.crystalPos `elem` f.crystals)
  pure [d{rate = 1.3} | d <- gray <> yellow]
  where
    crystal role = dissolves (scattering (paints.colour role) []) paints.crystalShape c.crystalPos . while

-- | The circle and the wall of the checkpoint of a number, in each of its looks: reached, next and after next.
-- The later ones are drawn over the earlier ones.
makeCheckpoint :: Paints -> Dissolving -> Int -> Checkpoint -> IO [Dissolve]
makeCheckpoint paints dissolves number c = do
  circle <- polygons [[rim (2 * pi * (i + 0.5) / 48) | i <- [0 .. 47]]]
  wall <- new "CylinderGeometry" (c.cpRadius, c.cpRadius, 0.49 :: Double, 64 :: Int, 1 :: Int, True)
  call_ wall "translate" (0 :: Double, 0.245 :: Double, 0 :: Double)
  let part shape role fields opacity holds = do
        made <- dissolves (scattering (paints.colour role) (("depthWrite" := False) : fields)) shape c.cpCentre (\f sinceReached -> if holds f sinceReached then opacity else 0)
        pure [d{spread = 0, rate = checkpointSpeed} | d <- made]
      flat = part circle
      upright role fields = part wall role (("alphaMap" := paints.wallFade) : fields)
  -- What is hidden of the next one's wall shows through, so that players know where to land. Only where something is in
  -- front of it (GreaterDepth). It is blended, but drawn with what is solid (CustomBlending), so that the wand can
  -- be drawn over it.
  let hidden = upright Green ["depthFunc" := (6 :: Int), "transparent" := False, "blending" := (5 :: Int)] 0.5 (\f _ -> ahead f == 1)
  concat
    <$> sequence
      [ flat Gray [] 0.25 (\f _ -> ahead f <= 0)
      , upright Gray [] 0.55 (\f since -> ahead f == 0 && not (next f since))
      , flat Green ["alphaMap" := paints.hole number] 0.85 next
      , upright Green [] 0.9 next
      , hidden >>= \ds -> ds <$ forM_ ds (\d -> setField d.mesh "renderOrder" (1 :: Int)) -- After what hides it.
      , flat Aqua [] 0.5 afterNext
      , upright Aqua [] 0.55 afterNext
      ]
  where
    rim a = V3 (c.cpRadius * cos a) 0.03 (-(c.cpRadius * sin a))
    ahead f = number - f.player.checkpoint
    -- While the first wave crosses a reached one, it clears the green off the gray.
    next f sinceReached = ahead f == 1 || ahead f == 0 && 0.7 * waveReach * waveAge (checkpointSpeed * sinceReached) < 1
    afterNext f _ = ahead f == 2

-- * Dissolving

-- | A mesh that fades out while it grows when it goes, and shrinks into place when it comes.
data Dissolve = Dissolve
  { mesh :: Object
  , paint :: Paint
  , middle :: Vec
  , spread :: Double
  -- ^ How much it grows, as a share of its size.
  , flying :: Double
  -- ^ How much of its opacity it starts to go with.
  , rate :: Double
  -- ^ How many times faster than 'fadeTime' it comes and goes.
  , wanted :: Frame -> Double -> Double
  -- ^ The opacity it should have, some seconds after the player reached their checkpoint.
  }

-- | How much of a mesh is there, from 0 to 1, its opacity when all of it is, and its
-- rotation.
data Presence = Presence {here :: Double, density :: Double, leaving :: Bool, spin :: Quaternion}
  deriving stock (Eq)

gone :: Presence
gone = Presence 0 0 True mempty

-- | How long it takes to come or go, in seconds.
fadeTime :: Double
fadeTime = 0.45

-- | How many times faster checkpoints dissolve and send out waves than other things.
checkpointSpeed :: Double
checkpointSpeed = 1.5

-- | Moves a level's dissolves on to a time, by some seconds.
comeAndGo :: Double -> Double -> Frame -> LevelView -> LevelView
comeAndGo time dt f v
  | v.settled == asked = v
  | otherwise = v{presences, reached, settled = if sinceReached > 2 && presences == v.presences then asked else Nothing}
  where
    asked = Just (f.player.checkpoint, f.player.collected, f.crystals, f.target, (.gaTime) <$> f.player.ga)
    -- A reached checkpoint sends out waves; going back to an earlier one doesn't.
    reached = case compare f.player.checkpoint (fst v.reached) of
      GT -> (f.player.checkpoint, time)
      LT -> (f.player.checkpoint, -1000)
      EQ -> v.reached
    sinceReached = time - snd reached
    -- Lists are lazy: what a frame leaves uncomputed would keep the frame before it, and
    -- so all of them, in memory.
    presences = let ps = zipWith fade v.dissolves v.presences in foldr seq ps ps
    fade d was
      | opacity <= 0 = was{here = was.here `approach` 0, leaving = True, spin}
      | was.here <= 0 = Presence (0 `approach` 1) opacity False spin
      | otherwise = Presence (was.here `approach` 1) (was.density `approach` opacity) False spin
      where
        opacity = d.wanted f sinceReached
        approach a b = a + clampTo step (b - a)
        step = d.rate * dt / fadeTime
        spin = if Just d.middle == aimedAt f then crystalSpin f d.middle else mempty

dissolve :: Dissolve -> Presence -> Presence -> IO ()
dissolve d was now = when (now /= was) $ do
  let shown = now.density * if now.leaving then d.flying * now.here * now.here else now.here
      scale = 1 + d.spread * (1 - now.here * now.here)
      pose = still{at = d.middle, turn = now.spin}
  place d.mesh (pose{size = V3 scale scale scale} <$ guard (now.here > 0))
  setOpacity d.paint shown
  -- The second pass makes three.js look up the shader again, twice a frame. What is
  -- solid doesn't need it, nor what doesn't fly: it is flat or has no depth.
  setSinglePass d.paint (shown >= 1 || d.spread == 0)

-- | The active crystal that GA flies to, or would.
aimedAt :: Frame -> Maybe Vec
aimedAt f = mfilter (`elem` f.crystals) f.target

-- * Building blocks

-- | Fog starts at this many metres and is fully thick at 'fogFar', where rendering stops.
fogNear :: Double
fogNear = 40

-- | Three.js's constant.
doubleSide :: Int
doubleSide = 2

basic, sheer, scattering :: Colour -> [Field] -> IO Paint
basic colour fields = new "MeshBasicMaterial" =<< object ("color" := colour : fields)

-- | For what is see-through all over.
sheer colour fields = basic colour (["transparent" := True, "depthWrite" := False] ++ fields)

-- | For a 'Dissolve'. The inside shows when the eye is in it. Three.js draws it before the outside.
scattering colour fields = basic colour (["transparent" := True, "side" := doubleSide] ++ fields)

-- | For 'addMerged': colours each pixel once, also where surfaces are equally near. The numbers
-- are three.js's NotEqualStencilFunc and ReplaceStencilOp.
merging :: Colour -> [Field] -> IO Paint
merging colour fields =
  basic colour (["transparent" := True, "forceSinglePass" := True, "depthWrite" := False, "alphaTest" := (0.001 :: Double), "stencilWrite" := True, "stencilFunc" := (517 :: Int), "stencilZPass" := (7681 :: Int)] ++ fields)

-- | Adds a see-through mesh that never adds up with others of the same order, nor with itself:
-- where they overlap, only the nearest shows. It hides what is behind it and drawn later.
addMerged :: Object -> Int -> Paint -> Geometry -> IO ()
addMerged group order paint shape = do
  -- First the depth of all of them, but not where they fade: what is behind has to show there. As a
  -- copy it has the same shader, and so exactly the same depth.
  depth <- copyOf paint
  setField depth "defines" (paint ! "defines")
  setField depth "colorWrite" False
  setField depth "stencilWrite" False
  setField depth "depthWrite" True
  setField depth "alphaTest" (1 :: Double)
  setOpacity depth 1
  setField paint "stencilRef" order
  forM_ [(depth, order), (paint, order + 1)] $ \(m, turn) -> do
    mesh <- newMesh shape m
    setField mesh "renderOrder" turn
    add group mesh

setAttribute :: Geometry -> MisoString -> Int -> [Double] -> IO ()
setAttribute geo name itemSize xs = do
  attr <- new "Float32BufferAttribute" . (,itemSize) =<< floats xs
  call_ geo "setAttribute" (name, attr)

-- | A shape of convex polygons.
polygons :: [[Vec]] -> IO Geometry
polygons faces = do
  let tris = [[a, b, c] | a : rest <- faces, (b, c) <- zip rest (drop 1 rest)]
      -- UVs from world position (10 m per unit) along the face's dominant axis.
      uvs = concat [concatMap (project (abs (cross (b - a) (c - a)))) tri | tri@[a, b, c] <- tris]
      project n (V3 x y z)
        | n.y >= n.x && n.y >= n.z = [x / 10, -(z / 10)]
        | n.x >= n.z = [z / 10, y / 10]
        | otherwise = [x / 10, y / 10]
  geo <- new "BufferGeometry" ()
  setAttribute geo "position" 3 (concat [[x, y, z] | tri <- tris, V3 x y z <- tri])
  setAttribute geo "uv" 2 uvs
  -- Only because three.js's own shapes have them: without, it would compile more shaders.
  call_ geo "computeVertexNormals" ()
  pure geo

-- | The camera-facing glow around a crystal.
glowSprite :: Colour -> IO Object
glowSprite colour = do
  density <- radialMask 128 [(0, 0.9), (0.3, 0.6), (1, 0)]
  paint <- new "SpriteMaterial" =<< object ["color" := colour, "alphaMap" := density, "depthWrite" := False, "transparent" := True]
  new "Sprite" [paint]

-- | A square texture this wide, of densities from its middle (0) to its edge (1), and
-- on to its corners.
radialMask :: Double -> [(Double, Double)] -> IO Texture
radialMask width = densityMask width width (Canvas.createRadialGradient (mid, mid, 0, mid, mid, mid))
  where
    mid = width / 2

-- | A texture of densities from its top (0) to its bottom (1).
linearMask :: [(Double, Double)] -> IO Texture
linearMask = densityMask 4 64 (Canvas.createLinearGradient (0, 0, 0, 64))

densityMask :: Double -> Double -> Canvas.Canvas Canvas.Gradient -> [(Double, Double)] -> IO Texture
densityMask width height gradient stops = canvasTexture (round width) (round height) $ do
  g <- gradient
  forM_ stops $ \(at, density) ->
    let grey = round (255 * density) in Canvas.addColorStop (at, rgba grey grey grey 1) g
  fillGradient g
  Canvas.fillRect (0, 0, width, height)

-- * Stars

makeStars :: Colour -> IO (Object, Paint)
makeStars colour = do
  geo <- new "BufferGeometry" ()
  let random seed limits = randomRs limits (mkStdGen seed)
      star height angle = let across = sqrt (1 - height * height) in [across * cos angle, height, across * sin angle]
  setAttribute geo "position" 3 (concat (take 320 (zipWith star (random 2 (0.01, 1)) (random 3 (0, 2 * pi)))))
  paint <- new "PointsMaterial" =<< object ["color" := colour, "transparent" := True, "sizeAttenuation" := False, "depthWrite" := False, "fog" := False]
  setField paint "defines" =<< object ["STARS" := True]
  (,paint) <$> new "Points" (geo, paint)

-- * Rain

-- | All raindrops. The GPU moves them: a drop is only sent to it when it starts to fall,
-- with where and when it will hit a surface.
data Rain = Rain
  { drops :: Object
  , hits :: JSVal
  -- ^ Where each drop hits, and when, in seconds.
  , surfaces :: JSVal
  -- ^ The way the surface faces there, and a random number from 0 to 1.
  , clock :: Object
  -- ^ The shader's time.
  }

-- | How many drops there are at a time, and how many start to fall in a second. Each
-- takes the place of the oldest.
dropCount, dropsPerSecond :: Int
dropCount = 3200
dropsPerSecond = 800

-- | In m/s, and in metres from the player.
dropSpeed, rainReach :: Double
dropSpeed = 9
rainReach = 26

makeRain :: Colour -> IO Rain
makeRain colour = do
  geo <- new "InstancedBufferGeometry" ()
  -- Triangles around a circle of radius 1, each with its number as z: the falling drop,
  -- its ripple, and the droplets that jump up.
  setAttribute geo "position" 3 (concat [[x, y, part] | part <- [0 .. 5], (x, y) <- [(-sqrt 3, -1), (sqrt 3, -1), (0, 2)]])
  let perDrop name = do
        Obj attribute <- new "InstancedBufferAttribute" . (,4 :: Int) =<< floats (replicate (4 * dropCount) (-1000)) -- Long gone.
        attribute <$ call_ geo "setAttribute" (name :: MisoString, attribute)
  hits <- perDrop "hit"
  surfaces <- perDrop "surface"
  clock <- new "Uniform" [0 :: Double]
  uniforms <- object ["time" := clock]
  defines <- object ["COLOUR" := glslColour colour, "SPEED" := show dropSpeed]
  drops <-
    newMesh geo
      =<< new "ShaderMaterial"
      =<< object
        [ "uniforms" := uniforms
        , "defines" := defines
        , "vertexShader" := rainVertex
        , "fragmentShader" := rainFragment
        , "transparent" := True
        , "depthWrite" := False
        , "side" := doubleSide
        ]
  setField drops "frustumCulled" False
  setField drops "renderOrder" (1 :: Int) -- Over the checkpoints' circles.
  pure Rain{drops, hits, surfaces, clock}

rainVertex :: MisoString
rainVertex =
  """
  uniform float time;
  attribute vec4 hit;
  attribute vec4 surface;
  varying vec2 vAt;
  varying float vDensity;
  flat varying int vPart;
  #include <fog_pars_vertex>

  void main() {
    vPart = int( position.z );
    vAt = position.xy;
    float since = time - hit.w;
    float height = - since * SPEED;
    vec3 middle = hit.xyz + vec3( 0.0, max( height, 0.0 ), 0.0 );
    vec3 toEye = cameraPosition - middle;
    float away = length( toEye );
    // What is thinner than a pixel is drawn a pixel wide, but fainter.
    float pixel = away / ( projectionMatrix[ 1 ][ 1 ] * 540.0 );
    vec3 across = normalize( cross( surface.xyz, vec3( 0.0, 0.0, 1.0 ) ) );
    vec3 along = cross( surface.xyz, across );
    vec3 right = normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) ); // Of the eye.
    vec3 at;

    if ( vPart == 0 ) {
      // It goes into the surface from its lower end on.
      float bottom = max( height, 0.0 );
      float top = height + 0.65;
      vDensity = top > 0.0 ? 0.7 : 0.0;
      at = hit.xyz + vec3( 0.0, position.y < 0.0 ? bottom : top, 0.0 );
      float width = max( 0.008, pixel );
      vDensity *= 0.008 / width;
      at += position.x * width * right;
    } else if ( vPart == 1 ) {
      float age = since / 0.9;
      float left = 0.9 * ( 1.0 - age ) * ( 1.0 - age );
      float radius = 0.14 + 0.16 * surface.w;
      vDensity = age > 0.0 && age < 1.0 ? left : 0.0;
      radius *= sqrt( max( age, 0.0 ) );
      at = hit.xyz + 0.045 * surface.xyz + radius * ( position.x * across + position.y * along );
    } else {
      // Thrown up and outward, and falling back.
      float angle = 1.5708 * ( position.z + 0.6 * sin( 40.0 * surface.w + 9.0 * position.z ) );
      float up = 0.9 + 0.6 * fract( 7.0 * surface.w + 0.37 * position.z );
      float jump = up * since - 3.0 * since * since;
      vDensity = since > 0.0 && jump > 0.0 ? 0.8 : 0.0;
      at = hit.xyz + 0.5 * since * ( cos( angle ) * across + sin( angle ) * along ) + jump * surface.xyz;
      float size = max( 0.011, pixel );
      vDensity *= 0.011 * 0.011 / ( size * size );
      at += size * ( position.x * right + position.y * normalize( cross( toEye, right ) ) );
    }
    // It swells and calms down about every 50 s, never twice the same: from a light
    // rain, with a sixth of the drops, to all of them.
    float amount = 0.5 - 0.3 * cos( 0.13 * time ) - 0.2 * cos( 0.049 * time );
    vDensity *= smoothstep( 0.0, 0.1, 0.15 + 0.95 * amount - fract( 61.0 * surface.w ) );
    // Gone before the fog starts, and not right in the player's face.
    vDensity *= smoothstep( 0.5, 3.0, away ) * ( 1.0 - smoothstep( 12.0, 25.0, away ) );
    gl_Position = vDensity > 0.0 ? projectionMatrix * viewMatrix * vec4( at, 1.0 ) : vec4( 2.0, 2.0, 2.0, 1.0 );
  }
  """

rainFragment :: MisoString
rainFragment =
  """
  varying vec2 vAt;
  varying float vDensity;
  flat varying int vPart;
  #include <fog_pars_fragment>

  // A ring this wide, blurred to at least a pixel.
  float ring( float from, float radius ) {
    float width = max( 0.1, fwidth( from ) );
    return 0.1 / width * max( 1.0 - abs( from - radius ) / width, 0.0 );
  }

  float ripple( float from ) {
    return ring( from, 0.88 ) + 0.5 * ring( from, 0.5 );
  }

  void main() {
    float from = length( vAt );
    float share = vPart == 0 ? max( 0.5 - 0.5 * vAt.y, 0.0 ) * max( 1.0 - vAt.x * vAt.x, 0.0 )
      : vPart == 1 ? ripple( from )
      : 1.0 - smoothstep( 0.5, 1.0, from );
    gl_FragColor = vec4( COLOUR, share * vDensity );
    #include <fog_fragment>
  }
  """

-- | Sends the drops to the GPU that started to fall since the last frame. When that was in another level, somewhere else
-- or without rain, all of them are due, some in each frame, as they take a while. It takes and gives those that are still
-- due. In the menu it only starts to rain.
drawRain :: Rain -> Bool -> Frame -> Motion -> Double -> [Int] -> IO [Int]
drawRain r newLevel f was time waiting = do
  place r.drops (still <$ guard f.options.rain)
  setField r.clock "value" time
  if f.options.rain then later <$ mapM_ send (new' ++ now) else pure []
  where
    send i = do
      let (at, hitTime, facing, random) = raindrop f.eye.y lowest centre below i
          slot = i `mod` dropCount
      setVertex r.hits slot at hitTime
      setVertex r.surfaces slot facing random
    elsewhere = newLevel || not was.raining || norm (f.eye - was.lastEye) > 3
    dropsAt t = floor (t * fromIntegral dropsPerSecond) :: Int
    latest = take dropCount (iterate (subtract 1) (dropsAt time))
    new' = if elsewhere then [] else takeWhile (> dropsAt was.time) latest
    (now, later) = splitAt 200 $ if elsewhere then [i | f.picked, i <- latest] else waiting
    -- It takes about a second to come down to the player, who will be further by then.
    centre = if elsewhere then f.eye else f.eye + horizontal (speedOf (time - was.time) was.lastEye f.eye)
    -- Without a map, it falls on a ground that doesn't show.
    lowest = f.eye.y - (if f.picked then 40 else 1.6)
    below = [s.poly | f.picked, s <- f.level.solids, near (.x) s.poly, near (.z) s.poly]
    near axis p = axis p.polyMin < axis centre + rainReach && axis p.polyMax > axis centre - rainReach

-- | Where and when a drop hits, the way the surface faces there, and a random number.
raindrop :: Double -> Double -> Vec -> [Poly] -> Int -> (Vec, Double, Vec, Double)
raindrop eyeHeight lowest centre below i = (V3 x ground z, started + (max ground eyeHeight + 10 - ground) / dropSpeed, facing, w)
  where
    (u, g1) = uniformR (0, 1) (mkStdGen i)
    (v, g2) = uniformR (0, 2 * pi) g1
    (w, _) = uniformR (0, 1) g2
    -- Denser close to the player.
    away = rainReach * u ** 0.7 :: Double
    V3 x _ z = centre + away *^ V3 (cos v) 0 (sin v)
    started = fromIntegral i / fromIntegral dropsPerSecond
    (ground, facing) = foldl' higher (lowest, up) (mapMaybe (topAt x z) below)
    higher a b = if fst b > fst a then b else a

-- * Waves

-- | How far a checkpoint's wave runs, in the checkpoint's radii.
waveReach :: Double
waveReach = 2.2

-- | How much of a wave's time has passed after some seconds: from 0 to 1 while it runs.
waveAge :: Double -> Double
waveAge = (/ 0.7)

type Wave = (Object, Paint)

-- | A ring with a crest near its edge, that runs outward over the ground.
makeWave :: Int -> IO Wave
makeWave colour = do
  density <- radialMask 256 [(0.6, 0), (0.8, 0.2), (0.92, 1), (1, 0)]
  paint <- sheer colour ["alphaMap" := density]
  geo <- new "RingGeometry" (0.6 :: Double, 1 :: Double, 64 :: Int)
  call_ geo "rotateX" [-(pi / 2) :: Double]
  ring <- newMesh geo paint
  setField ring "renderOrder" (1 :: Int) -- Over the checkpoint's circle.
  pure (ring, paint)

-- | Shows a wave around a point on the ground, by its radius and its 'waveAge'.
runWave :: Wave -> Vec -> Double -> Double -> IO ()
runWave (ring, paint) from radius age = do
  place ring (still{at = from + V3 0 0.04 0, size = V3 radius 1 radius} <$ guard (age > 0 && age < 1))
  setOpacity paint (1 - age)

-- * The wand

data Wand = Wand
  { another :: Bool -> IO (Object, Paint)
  -- ^ One more, gray or not.
  , tip :: Tip
  }

-- | The wand's tip, and where the end of the wand points (it may be crooked), in the
-- wand's space.
data Tip = Tip {point :: Vec, along :: Vec}

-- | In camera space. A narrow FOV zooms in, so the wand is held farther away, to stay as large
-- and in the same corner.
wandBase :: Frame -> Vec
wandBase f = V3 0.82 (-0.52) (0.15 - 1.04 / tan (f.options.fov * pi / 360))

wandLength :: Double
wandLength = 0.62

wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 (-0.52) 0.35 (-0.3)))

-- | The model that web/index.html loads (web/models/README.md), painted and scaled to
-- 'wandLength'. The beam starts at its @Tip@.
makeWand :: (Role -> Colour) -> IO Wand
makeWand colour = do
  -- 'await' is lazy.
  model <- evaluate =<< await =<< jsg "wand"
  call_ model "removeFromParent" ()
  call_ model "updateMatrixWorld" [True]
  marked <- call model "getObjectByName" ["Tip" :: MisoString]
  let ofTip (V3 x y z) = do
        p <- call marked "localToWorld" [new "Vector3" (x, y, z) :: IO Object]
        V3 <$> get p "x" <*> get p "y" <*> get p "z"
  top <- ofTip 0
  ahead <- ofTip up
  modelScale <- model ! "scale"
  let scale = wandLength / norm top
  call_ modelScale "multiplyScalar" [scale]
  let another isGray = do
        paint <- basic (colour (if isGray then Gray else Wood)) []
        copy <- call model "clone" ()
        copied <- descendants copy
        forM_ copied $ \o -> do
          setField o "material" paint
          setField o "renderOrder" (2 :: Int) -- Over a checkpoint that shows through walls.
        group <- new "Group" ()
        (group, paint) <$ call_ group "add" [copy]
  pure Wand{another, tip = Tip{point = scale *^ top, along = normalize (ahead - top)}}

descendants :: JSVal -> IO [JSVal]
descendants o = do
  children <- get o "children"
  (o :) . concat <$> mapM descendants (children :: [JSVal])

-- | What a player holds: the wand, the gray one in its place while the run stands still, the beam and the leaf.
data Held = Held {stick :: Object, grayStick :: Object, beam :: Object, leaf :: Leaf}

-- | With how much of it is there, from 0 to 1, and where the wand is.
drawHeld :: Tip -> Double -> Held -> Frame -> Motion -> Pose -> IO ()
drawHeld tip there h f moves pose = do
  forM_ [(h.stick, isNothing), (h.grayStick, isJust)] $ \(stick, wanted) -> place stick (pose <$ guard (wanted f.player.skippedFrom))
  place h.beam (beamFrom (onWand f moves.hand tip.point) . fst <$> f.player.beam)
  drawLeaf there h.leaf f moves.leafNow

-- | A beam from the tip of a wand to a crystal.
beamFrom :: Vec -> Vec -> Pose
beamFrom start end = still{at = start + 0.5 *^ way, turn = fromUnitVectors up (normalize way), size = V3 0.035 (norm way) 0.035}
  where
    way = end - start

-- * Ghosts

-- | Another player: where their feet are, and what they see.
data Ghost = Ghost {name :: MisoString, feet :: Vec, sees :: Frame}

-- | All of it is in the figure. The paints come with their opacity from afar, but for the leaf's.
data GhostView = GhostView {name :: MisoString, figure :: Object, trunk :: Object, held :: Held, tag :: Object, fading :: [(Paint, Double)], moves :: Motion}

makeGhost :: Scene3D -> Props -> Double -> Ghost -> IO GhostView
makeGhost s p time g = do
  figure <- new "Group" ()
  capsule <- new "CapsuleGeometry" (playerRadius, standHeight - 2 * playerRadius)
  call_ capsule "translate" (0 :: Double, standHeight / 2, 0 :: Double)
  -- Its inside, which looks the same and still shows when the eye is in it.
  skin <- sheer (s.colour Fg) ["side" := (1 :: Int)]
  trunk <- newMesh capsule skin
  (stick, wood) <- p.wand.another False
  (grayStick, grayWood) <- p.wand.another True
  forM_ [wood, grayWood] $ \paint -> setField paint "transparent" True
  -- Before all else that is see-through, since it hides what is behind it.
  forM_ [stick, grayStick] $ \wand -> setField wand "renderOrder" (-1 :: Int)
  light <- sheer (s.colour Yellow) []
  beam <- copyOf p.held.beam
  setField beam "material" light
  leaf <- makeLeaf (s.colour Green)
  letters <- canvasTexture 512 64 $ do
    Canvas.font "40px 'Google Sans', sans-serif"
    Canvas.textAlign Canvas.TextAlignCenter
    Canvas.fillStyle (Canvas.color white)
    Canvas.fillText (g.name, 256, 46)
  -- Equally large from everywhere, and it shows through walls and fog.
  ink <- new "SpriteMaterial" =<< object ["color" := s.colour Fg, "map" := letters, "depthTest" := False, "fog" := False, "sizeAttenuation" := False]
  tag <- new "Sprite" [ink]
  mapM_ (add figure) [trunk, stick, grayStick, beam, leaf.blade, tag]
  add s.scene figure
  pure GhostView{name = g.name, figure, trunk, held = Held{..}, tag, fading = [(skin, 0.5), (wood, 1), (grayWood, 1), (light, 0.8), (ink, 1)], moves = motionless time}

-- | It fades from 2 m to 0.5 m away from the eye, so that it never hides where to go. Its wand moves as its player sees it.
drawGhost :: Tip -> Double -> Vec -> GhostView -> Ghost -> IO GhostView
drawGhost tip time eye v g = do
  place v.figure (still <$ guard (there > 0))
  forM_ v.fading $ \(paint, opacity) -> setOpacity paint (there * opacity)
  place v.trunk (Just still{at = g.feet, size = V3 1 (tall / standHeight) 1})
  drawHeld tip there v.held f moves still{at = onWand f moves.hand 0, turn = f.view <> moves.hand}
  place v.tag (Just still{at = g.feet + (tall + 0.4) *^ up, size = V3 0.4 0.05 1})
  pure v{moves}
  where
    f = g.sees
    there = clamp01 ((norm (f.eye - eye) - 0.5) / 1.5)
    moves = advance tip time f v.moves
    tall = (f.eye - g.feet).y + eyeBelowTop

-- * How the wand moves

-- | The rotation of the wand and the target crystal's angle when a GA starts: how much is
-- left of the wiggle, from 1 to 0, and its angle now.
wiggleOf :: Frame -> (Double, Double)
wiggleOf f = (left, 0.3 * left * sin (20 * (1 - left)))
  where
    left = maybe 0 (\g -> max 0 (1 - g.gaTime / 0.45)) f.player.ga

-- | The target crystal rocks about the line to the eye, and spins half a turn, which ends
-- looking as it began.
crystalSpin :: Frame -> Vec -> Quaternion
crystalSpin f crystal = axisAngle (normOr up (f.eye - crystal)) (1.6 * angle) <> axisAngle up (pi * left ^ (3 :: Int))
  where
    (left, angle) = wiggleOf f

-- | The wand casts a bhop: it strikes down at the ground and swings back in a loop.
strike :: Frame -> Quaternion
strike f
  | cast > 0 = axisAngle up (0.35 * cast * sin (2 * pi * swing)) <> axisAngle (V3 1 0 0) (-(0.9 * cast * sin (pi * swing)))
  | otherwise = mempty
  where
    cast = maybe 0 (\(_, t) -> 1 - t / 0.5) f.bhop
    swing = sqrt (1 - cast)

-- | Where a point of the wand is in the world, by the wand's 'hand'.
onWand :: Frame -> Quaternion -> Vec -> Vec
onWand f hand p = f.eye + rotate f.view (wandBase f + rotate hand p)

-- * Swaying

-- | Something on a spring that leans as it is moved.
data Sway = Sway
  { anchor :: Vec
  , speed :: Vec
  -- ^ Smoothed, since frames are never evenly spaced.
  , lean :: Vec
  -- ^ How far its end is from where it rests, in its own lengths.
  , leaning :: Vec
  }

resting :: Vec -> Sway
resting anchor = Sway anchor 0 0 0

-- | A leaf leans, as an acceleration from its speed and acceleration: air drags it
-- back for as long as it moves, and it swings around loosely.
leafSway :: Vec -> Vec -> Sway -> Vec
leafSway v _ s = (-150) *^ (0.045 *^ v + s.lean) - 10 *^ s.leaning

-- | The wand is heavy and held in a hand: it lags behind when the hand speeds up,
-- stops or turns, and the hand brings it back slowly.
wandSway :: Vec -> Vec -> Sway -> Vec
wandSway _ a s = (-0.3) *^ a - 60 *^ s.lean - 12 *^ s.leaning

swaying :: (Vec -> Vec -> Sway -> Vec) -> Double -> Vec -> Sway -> Sway
swaying how dt now was = Sway now speed (was.lean + step *^ leaning) leaning
  where
    step = max 0.001 (min 0.05 dt)
    change = min 1 (20 * step) *^ (speedOf dt was.anchor now - was.speed)
    speed = was.speed + change
    leaning = was.leaning + step *^ how speed (change ^/ step) was

-- | The speed between two points, up to 20 m/s, so that a respawn isn't a jolt.
speedOf :: Double -> Vec -> Vec -> Vec
speedOf dt a b = min 1 (20 / max 1 (norm v)) *^ v
  where
    v = (b - a) ^/ max 0.001 dt

-- | The rotation of something that points along a direction and leans.
leant :: Vec -> Sway -> Quaternion
leant along sway = fromUnitVectors along (normOr along (along + sway.lean))

-- * The leaf

-- | A leaf on the wand while a bhop is stored. It falls off when the bhop is used.
data Leaf = Leaf
  { blade :: Object
  , paint :: Paint
  , growth :: Texture
  -- ^ Slides along the leaf to show it from its root to its tip.
  }

-- | A leaf that points down from the origin.
makeLeaf :: Colour -> IO Leaf
makeLeaf green = do
  blade <- new "Group" ()
  setField blade "renderOrder" (6 :: Int) -- Over the waves and what is merged.
  growth <- linearMask [(0.4, 0), (0.6, 1)]
  paint <- sheer green ["alphaMap" := growth, "side" := doubleSide, "forceSinglePass" := True]
  halves <- polygons [[leafLength *^ V3 (side * x) (-y) (0.3 * x) | (x, y) <- [(0, 0), (0.17, 0.18), (0.25, 0.4), (0.18, 0.7), (0, 1)]] | side <- [1, -1]]
  add blade =<< newMesh halves paint
  pure Leaf{blade, paint, growth}

data LeafState = LeafState
  { bend :: Sway
  , from :: Vec
  -- ^ The leaf's root, seen from the eye.
  , falling :: Vec
  -- ^ How fast it falls, seen from the eye.
  , grown :: Double
  -- ^ From 0 to 1.
  , fallen :: Double
  -- ^ How much of its fall has passed, from 0 (still on the wand) to 1 (gone).
  }

-- | On top of the stick of web/models/wand.glb, just below its fork, in the wand's space.
leafRoot :: Vec
leafRoot = V3 0 0.275 (-0.05)

leafLength :: Double
leafLength = 0.15

-- | Moves the leaf on by some seconds, from the eye in the last frame and where its root is
-- on the wand. It grows in 0.35 s and falls for 0.8 s.
moveLeaf :: Double -> Frame -> Vec -> Vec -> LeafState -> LeafState
moveLeaf dt f eyeWas root was
  | f.player.bhopStored && was.fallen > 0 = LeafState{bend = resting root, from = root - f.eye, falling = 0, grown = 0, fallen = 0}
  | f.player.bhopStored = was{bend = swaying leafSway dt root was.bend, from = root - f.eye, grown = min 1 (was.grown + step / 0.35)}
  | otherwise = was{falling, from = was.from + step *^ falling, fallen = min 1 (was.fallen + step / 0.8)}
  where
    step = min 0.05 dt
    -- Mostly carried along with the player, or it would be gone at once.
    falling = was.falling + step *^ (V3 0 (-3) 0 - 0.25 *^ speedOf dt eyeWas f.eye - 2 *^ was.falling)

-- | With how much of it is there, from 0 to 1.
drawLeaf :: Double -> Leaf -> Frame -> LeafState -> IO ()
drawLeaf there leaf f l = do
  place leaf.blade (still{at = f.eye + l.from, turn = leant (rotate hanging (V3 0 (-1) 0)) l.bend <> hanging <> flutter} <$ guard (l.fallen < 1))
  -- 'polygons' has 10 m to a texture unit. The leaf is as long as 0.4 of the texture.
  setCoordinates leaf.growth 0 (-(4 / leafLength)) 0 (0.6 * (1 - l.grown))
  setOpacity leaf.paint (there * (1 - l.fallen ^ (2 :: Int)))
  where
    hanging = f.view <> strike f <> axisAngle (V3 0 0 1) (pi + 0.1)
    -- It turns over as it falls.
    flutter = axisAngle (V3 0 0 1) (2 * l.fallen + 0.6 * sin (8 * l.fallen))

-- * What moves

-- | What moves by itself in every level, at the time of a frame, in seconds.
data Motion = Motion
  { time :: Double
  , lastEye :: Vec
  , raining :: Bool
  , aim :: Quaternion
  -- ^ The wand's rotation toward the target.
  , swayNow :: Sway
  -- ^ Of the whole wand, in the world.
  , hand :: Quaternion
  -- ^ The wand's rotation, seen from the camera.
  , leafNow :: LeafState
  }

motionless :: Double -> Motion
motionless time = Motion{time, lastEye = 0, raining = False, aim = wandRest, swayNow = resting 0, hand = wandRest, leafNow}
  where
    leafNow = LeafState{bend = resting 0, from = 0, falling = 0, grown = 0, fallen = 1}

advance :: Tip -> Double -> Frame -> Motion -> Motion
advance tip time f was = Motion{lastEye = f.eye, raining = f.options.rain, ..}
  where
    dt = time - was.time
    -- The tip points at the crystal, not the whole wand, which is crooked.
    aimed = maybe wandRest (\b -> aiming tip.point tip.along wandRest (rotate (conjugate f.view) (b - f.eye) - wandBase f)) f.target
    aim = between was.aim aimed 0.25
    steady = strike f <> aim
    along = rotate (f.view <> steady) up
    swayNow = swaying wandSway dt (f.eye + rotate f.view (wandBase f) + wandLength *^ along) was.swayNow
    hand = conjugate f.view <> leant along swayNow <> f.view <> steady <> axisAngle (V3 0 0 1) (snd (wiggleOf f))
    leafNow = moveLeaf dt f was.lastEye (onWand f hand leafRoot) was.leafNow

-- * Drawing

-- | Also draws one of the previews, if they show. There may be none yet.
draw :: Scene3D -> Maybe [Preview] -> Frame -> IO ()
draw s previews f = do
  old <- readIORef s.drawn
  window <- windowSize
  when ((old.window, old.lens) /= (window, f.options.fov)) $ resize s window f.options.fov
  time <- (/ 1000) <$> Miso.FFI.now
  place s.camera (Just still{at = f.eye, turn = f.view})
  dropsDue <- drawRain s.rainfall (f.picked && Just f.levelNumber /= ((.shown) <$> old.levelView)) f old.motion time old.dropsDue
  paints <- if f.picked || isJust previews then Just <$> maybe (makePaints s.colour) pure old.paints else pure old.paints
  -- One step a frame, so that the menu stays smooth.
  shown <- sequence (turnPage s <$> old.paints <*> pure time <*> previews <*> pure old.album)
  -- What playing needs, once all previews are there, so that a map starts fast.
  wandLoaded <- isReady . Obj =<< jsg "wand"
  props <- if isNothing old.props && (f.picked || wandLoaded && any ((/= "") . (.open)) old.album) then Just <$> makeProps s else pure old.props
  let now = old{window, lens = f.options.fov, paints, props, dropsDue, album = shown `mplus` old.album}
  writeIORef s.drawn
    =<< case (paints, props) of
      (Just p, Just q) | f.picked -> drawLevel s p q f time old now
      _notPicked -> pure now{motion = old.motion{time, lastEye = f.eye, raining = f.options.rain}}
  ready <- isReady s.scene
  when ready $ do
    forM_ shown $ \a -> uncurry (renderTo s.renderer a.sheet) previewSize a.stage a.lookout =<< toJSVal a.open
    render s.renderer s.scene s.camera

-- | Moves everything but the rain. Takes what the last frame drew, and that with this frame's
-- window.
drawLevel :: Scene3D -> Paints -> Props -> Frame -> Double -> Drawn -> Drawn -> IO Drawn
drawLevel s paints p f time old now = do
  before <- levelFor s.scene paints f old.levelView
  let was = old.motion
      motion = advance p.wand.tip time f was
      lv = comeAndGo time (time - was.time) f before
  when (isNothing old.levelView || old.window /= now.window) $ setField p.starPaint "size" (fromIntegral (snd now.window) / 500 :: Double)
  drawSky (p.sky, p.starPaint) f time
  unless (isJust before.settled && before.settled == lv.settled) $ sequence_ (zipWith3 dissolve lv.dissolves before.presences lv.presences)
  forM_ (listToMaybe (drop f.player.checkpoint f.level.checkpoints)) $ \c -> do
    let age = waveAge (checkpointSpeed * (time - snd lv.reached))
        run behind wave = runWave wave c.cpCentre (c.cpRadius * waveReach * (age - behind)) (age - behind)
        -- 'polygons' has 10 m to a texture unit.
        k = 5 / (c.cpRadius * waveReach * max 0.06 age)
    setCoordinates (paints.hole f.player.checkpoint) k k 0.5 0.5
    -- All of the next one is at the texture's corner, outside the hole.
    setCoordinates (paints.hole (f.player.checkpoint + 1)) 0 0 0 0
    zipWithM_ run [0, 0.3] p.checkpointWaves
  -- It keeps up with the player, who would outrun it.
  let (ground, bhopAge) = maybe (0, 1) (fmap waveAge) f.bhop
  runWave p.bhopWave (withY ground f.eye) (6 * (1 - (1 - bhopAge) ^ (2 :: Int))) bhopAge
  -- The outline of an ellipsoid: tall from the side, round from above and below.
  let glowAt crystal = still{at = crystal, size = V3 1.9 (norm (V3 (2.5 * x) (1.9 * y) (2.5 * z))) 1}
        where
          V3 x y z = normOr up (f.eye - crystal)
  place p.halo (glowAt <$> aimedAt f)
  drawHeld p.wand.tip 1 p.held f motion still{at = wandBase f, turn = motion.hand}
  wayView <- wayFor s f old.wayView
  known <-
    if map (.name) old.ghosts == map (.name) f.others
      then pure old.ghosts
      else do
        forM_ old.ghosts (dispose . (.figure))
        mapM (makeGhost s p time) f.others
  ghosts <- zipWithM (drawGhost p.wand.tip time f.eye) known f.others
  pure now{levelView = Just lv, wayView, ghosts, motion}

-- | Draws the first frame, without the wand, as the data URL of a JPEG, because not every site shows WebP.
picture :: Scene3D -> Frame -> IO MisoString
picture s f = do
  -- This makes the wand.
  draw s Nothing f
  call_ s.camera "clear" ()
  draw s Nothing f
  fromJSValUnchecked =<< call (s.renderer ! "domElement") "toDataURL" ("image/jpeg" :: MisoString, 0.9 :: Double)

resize :: Scene3D -> (Int, Int) -> Double -> IO ()
resize s (w, h) fov = do
  call_ s.renderer "setSize" (w, h)
  setLens s.camera (w, h) fov

-- | For a picture this large, with a FOV.
setLens :: Object -> (Int, Int) -> Double -> IO ()
setLens camera (w, h) fov = do
  setField camera "fov" (360 / pi * atan (9 / 16 * tan (fov * pi / 360)))
  setField camera "aspect" (fromIntegral w / fromIntegral h :: Double)
  call_ camera "updateProjectionMatrix" ()

-- * Previews

-- | A map's preview: the id of the page's canvas that shows it, and what is on it.
data Preview = Preview {canvasId :: MisoString, sees :: Frame}

-- | All previews are drawn in one scene, that shows one map at a time.
data Album = Album
  { stage :: Object
  , lookout :: Object
  -- ^ Its camera.
  , sheet :: JSVal
  -- ^ What it is drawn on.
  , stars :: (Object, Paint)
  , uncut :: Paints
  -- ^ The game's paints, but for its hole in the green circle.
  , starts :: Map MisoString Object
  -- ^ The meshes of the maps' first sections, by the ids of their canvases.
  , open :: MisoString
  -- ^ The one that shows, if any.
  }

-- | Readies the album for the preview after the one that was drawn last. Before that, in frames of their own, it makes the
-- album and what is new in it.
turnPage :: Scene3D -> Paints -> Double -> [Preview] -> Maybe Album -> IO Album
turnPage s paints time previews = \case
  Nothing -> makeAlbum s paints
  Just album -> do
    forM_ (Map.lookup album.open album.starts) (`place` Nothing)
    case find (\p -> Map.notMember p.canvasId album.starts) previews of
      Just new' -> do
        start <- makeStart s album new'
        pure album{starts = Map.insert new'.canvasId start album.starts, open = ""}
      Nothing -> do
        let (before, rest) = break ((== album.open) . (.canvasId)) previews
        ready <- filterM (isReady . snd) [(p, start) | p <- drop 1 rest <> before <> take 1 rest, Just start <- [Map.lookup p.canvasId album.starts]]
        forM_ (listToMaybe ready) $ \(p, start) -> do
          place start (Just still)
          place album.lookout (Just still{at = p.sees.eye, turn = p.sees.view})
          drawSky album.stars p.sees time
        pure album{open = maybe "" ((.canvasId) . fst) (listToMaybe ready)}

makeAlbum :: Scene3D -> Paints -> IO Album
makeAlbum s paints = do
  (stage, lookout) <- foggy s.colour
  setLens lookout previewSize 73
  Obj sheet <- new "WebGLRenderTarget" . (fst previewSize,snd previewSize,) =<< object ["samples" := (4 :: Int), "stencilBuffer" := True, "colorSpace" := ("srgb" :: MisoString), "internalFormat" := ("RGBA8" :: MisoString)]
  -- So that three.js draws the same colours as on the screen, with the same shaders.
  setField sheet "isXRRenderTarget" True
  stars <- makeStars (s.colour Fg)
  add stage (fst stars)
  compile s.renderer stage lookout stage
  whole <- copyOf (paints.hole 0)
  -- All of the circle is at the texture's corner, outside the hole.
  setCoordinates whole 0 0 0 0
  pure Album{stage, lookout, sheet, stars, uncut = paints{hole = const whole}, starts = Map.empty, open = ""}

-- | The size of a preview's canvas.
previewSize :: (Int, Int)
previewSize = (480, 270)

makeStart :: Scene3D -> Album -> Preview -> IO Object
makeStart s album p = do
  (start, dissolves) <- buildLevel ((> 0) . opacity) album.uncut emptyLevel (startOf p.sees.level)
  add album.stage start
  forM_ dissolves $ \d -> dissolve d gone (Presence 1 (opacity d.wanted) False mempty)
  compile s.renderer start album.lookout album.stage
  place start Nothing
  pure start
  where
    opacity wanted = wanted p.sees 1000

-- | A level with only the checkpoints, crystals and orbs that show at its start.
startOf :: Level -> Level
startOf l = l{checkpoints = take 3 l.checkpoints, crystals = [c | c <- l.crystals, c.crystalTurn.turnCheckpoint <= 1], orbs = [o | o <- l.orbs, o.orbSection <= 1]}

drawSky :: (Object, Paint) -> Frame -> Double -> IO ()
drawSky (sky, paint) f time = do
  -- In the fog, so what is almost lost in it doesn't hide them.
  place sky (Just still{at = f.eye, size = 95})
  setOpacity paint time
