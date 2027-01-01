{-# LANGUAGE MultilineStrings #-}

-- | Draws the level with three.js, from the polygons the physics collides with.
module Render (Scene3D, Frame (..), Ghost (..), Preview (..), setup, close, draw, previewSize) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Miso.CSS.Color (rgba, white)
import Miso.Canvas qualified as Canvas
import Miso.FFI qualified
import Mparkour.Level
import Mparkour.Options (Options (..))
import Mparkour.Player (Ga (..), PlayerState (..), orbActive)
import Mparkour.Scheme
import Mparkour.Ways (Route (..))
import Shading
import System.Random (mkStdGen, randomRs, uniformR)
import Three
import Web

data Scene3D = Scene3D
  { renderer :: JSVal
  , scene :: Object
  , camera :: Object
  , colour :: Role -> Colour
  , rainfall :: Rain
  , paints :: IO Paints
  -- ^ Made 'once' they are used, like the props.
  , props :: IO Props
  , drawn :: IORef Drawn
  }

-- | What there is with every map.
data Props = Props
  { newHeld :: Object -> IO Held
  -- ^ What one more player holds, in a scene or a branch.
  , tip :: Tip
  , held :: Held
  , halo :: Object
  -- ^ The glow of the targeted crystal.
  , bhopWave :: Object
  , checkpointWaves :: [Object]
  , sky :: Object
  }

-- | What the last frame drew.
data Drawn = Drawn
  { lens :: ((Int, Int), Double, Double)
  -- ^ The window, the FOV and the pixel ratio.
  , album :: Maybe Album
  -- ^ Once a preview has been drawn.
  , levelView :: Maybe LevelView
  , wayView :: (Maybe Route, Object)
  -- ^ The way that is drawn.
  , ghosts :: [GhostView]
  , nextDrop :: Maybe Int
  -- ^ The first raindrop that the GPU doesn't have yet, while it rains.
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
setup colour parent = traverse (setupWith colour parent) =<< fromJSValUnchecked =<< call (jsg "window") "takeRenderer" ()

setupWith :: (Role -> Colour) -> JSVal -> JSVal -> IO Scene3D
setupWith colour parent renderer = do
  call_ parent "append" [renderer ! "domElement"]
  (scene, camera) <- foggy colour
  rainfall <- makeRain (colour Fg4)
  add scene rainfall.drops
  compile renderer scene camera scene
  paints <- once (makePaints colour)
  props <- once (makeProps renderer scene camera colour)
  time <- (/ 1000) <$> Miso.FFI.now
  noWay <- new "Group" ()
  drawn <- newIORef Drawn{lens = ((0, 0), 0, 0), album = Nothing, levelView = Nothing, wayView = (Nothing, noWay), ghosts = [], nextDrop = Nothing, motion = motionless time}
  pure Scene3D{..}

-- | An action that only runs the first time, and gives the same from then on.
once :: IO a -> IO (IO a)
once make = do
  made <- newIORef Nothing
  let make' = make >>= \new' -> new' <$ writeIORef made (Just new')
  pure (maybe make' pure =<< readIORef made)

-- | An empty scene and its camera.
foggy :: (Role -> Colour) -> IO (Object, Object)
foggy colour = do
  scene <- new "Scene" ()
  setField scene "background" =<< new "Color" [colour Bg]
  setField scene "fog" =<< new "Fog" (colour Bg, 40 :: Double, fogFar) -- It is fully thick where rendering stops.
  (scene,) <$> new "PerspectiveCamera" (1 :: Double, 1 :: Double, 0.05 :: Double, fogFar)

makeProps :: JSVal -> Object -> Object -> (Role -> Colour) -> IO Props
makeProps renderer scene camera colour = do
  sky <- makeStars (colour Stars) 0.38
  (newHeld, tip) <- makeWand colour
  held <- newHeld scene
  halo <- glowSprite (colour Yellow)
  bhopWave <- makeWave (colour Green)
  checkpointWaves <- mapM (makeWave . colour) [Green, Gray]
  -- Never shown: for the shaders of what flies when it dissolves.
  flying <- shape "BoxGeometry" [] >>= \box -> newMesh box =<< scattering (colour Gray) []
  forM_ (flying : sky : halo : bhopWave : checkpointWaves) $ \o -> add scene o >> place o Nothing
  compile renderer scene camera scene
  pure Props{..}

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
  , sphere :: Geometry
  -- ^ Its radius is 1, like that of a checkpoint's circle and wall.
  , circle :: Geometry
  , wall :: Geometry
  , wallFade :: Texture
  }

makePaints :: (Role -> Colour) -> IO Paints
makePaints colour = do
  let gridded shade line = do
        paint <- basic shade []
        paint <$ (setField paint "defines" =<< object ["USE_UV" := True, "GRID_LINE" := glslColour line])
      isFloor face = face.fNormal.y >= walkableNormalY
      contrast c = norm (channels c - channels (colour Wall))
      -- Halfway from the walls' colour to the one closest to it, for little contrast.
      onWalls = case sortOn contrast (delete (colour Wall) (map colour [Bg, Bg1, Bg2, Bg3])) of
        line : _ -> blend 0.5 (colour Wall) line
        [] -> colour Wall
  ground <- gridded (blend 0.5 (colour Bg) (colour Bg1)) (colour Bg1)
  side <- gridded (colour Wall) onWalls
  slipperyTop <- basic (colour SlickTop) []
  slipperySide <- basic (colour Slick) []
  killZone <- merging (colour Red) ["opacity" := (0.35 :: Double)]
  crystalShape <- shape "OctahedronGeometry" [1]
  sphere <- shape "SphereGeometry" [1, 32, 20]
  circle <- shape "CircleGeometry" [1, 48]
  call_ circle "rotateX" [-(pi / 2) :: Double]
  wall <- shape "CylinderGeometry" [1, 1, 1, 64, 1, 1]
  wallFade <- densityMask (Canvas.createLinearGradient (0, 0, 0, 256)) [(0, 0.1), (1, 1)]
  mapM_ keep [ground, side, slipperyTop, slipperySide, killZone]
  mapM_ keep [crystalShape, sphere, circle, wall]
  let surfaces = [(Ground, isFloor, ground), (Ground, not . isFloor, side), (Slippery, isFloor, slipperyTop), (Slippery, not . isFloor, slipperySide)]
  pure Paints{..}

-- | What is drawn of one level.
data LevelView = LevelView
  { shown :: Int
  , built :: Level
  -- ^ What there are meshes of: an infinite level grows.
  , meshes :: Object
  , dissolves :: [Dissolve]
  , settled :: Maybe (Int, Set Int, [Vec], Maybe Vec, Maybe Double)
  -- ^ They don't change while the checkpoint, the orbs picked up, the active crystals, the
  -- target and the time since GA started are these. Nothing while something comes or goes.
  , reached :: (Int, Double)
  -- ^ The checkpoint the player is at, and when they reached it.
  }

-- | The view of the frame's level: the one there is, with more for what was added to the
-- level, or a new one for a new level.
levelFor :: Scene3D -> Frame -> Maybe LevelView -> IO LevelView
levelFor s f view =
  s.paints >>= \paints -> case view of
    Just v | v.shown == f.levelNumber -> do
      -- One checkpoint a frame, as each takes a while.
      let level = firstCheckpoints (length v.built.checkpoints + 1)
          size l = (length l.solids, length l.checkpoints)
      if size level == size v.built
        then pure v
        else do
          more <- buildLevel paints v.meshes v.built level
          pure v{built = level, dissolves = v.dissolves ++ more, settled = Nothing}
    old -> do
      -- With the checkpoints that show.
      let level = firstCheckpoints (f.player.checkpoint + 3)
      meshes <- new "Group" ()
      dissolves <- buildLevel paints meshes emptyLevel level
      add s.scene meshes
      -- Only now, so that three.js keeps the shaders that both use.
      forM_ old (dispose . (.meshes))
      pure LevelView{shown = f.levelNumber, built = level, meshes, dissolves, settled = Nothing, reached = (f.player.checkpoint, -1000)}
  where
    firstCheckpoints n = f.level{checkpoints = take n f.level.checkpoints}

-- | The way that the frame shows: a thin line, yellow while GA pulls, orange after the launch and
-- green after a bhop, with a crystal where each starts.
wayFor :: Scene3D -> Frame -> (Maybe Route, Object) -> IO (Maybe Route, Object)
wayFor s f (was, old)
  | was == f.way = pure (was, old)
  | otherwise = do
      dispose old
      branch <- new "Group" ()
      forM_ (zip3 [Yellow, Orange, Green] [0 :: Int ..] (maybe [] (.trail) f.way)) $ \(role, i, points) -> do
        paint <- merging (s.colour role) ["opacity" := (0.8 :: Double), "side" := doubleSide]
        setField paint "defines" =<< object ["FADES_NEAR" := True]
        let joints = thinned points
        addMerged branch 2 paint =<< polygons (concat (zipWith (rod 0.03) joints (drop 1 joints)) ++ concat [gem 0.2 p | i > 0, p <- take 1 points])
      add s.scene branch
      pure (f.way, branch)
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

-- | Adds the meshes to a branch of what a level has more than it had before, and gives those that come and go.
buildLevel :: Paints -> Object -> Level -> Level -> IO [Dissolve]
buildLevel paints branch before level = do
  forM_ paints.surfaces $ \(material, has, paint) ->
    shapes [face | s <- added (.solids), s.material == material, face <- s.poly.pFaces, has face] $ \geo -> add branch =<< newMesh geo paint
  -- After the ways, which would be hidden behind them.
  shapes (concatMap (.pFaces) (added (.killZones))) (addMerged branch 4 paints.killZone)
  mapM (dissolving paints branch) $
    concat (zipWith (orbLooks paints) [length before.orbs ..] (added (.orbs)))
      ++ concatMap (crystalLooks paints) (added (.crystals))
      ++ concat (zipWith (checkpointLooks paints) [length before.checkpoints ..] (added (.checkpoints)))
  where
    added :: (Level -> [a]) -> [a]
    added things = drop (length (things before)) (things level)
    shapes faces with = unless (null faces) $ with =<< polygons (map (.fVerts) faces)

-- | What is on the way to a checkpoint that is hidden is hidden too.
onTheWay :: Int -> Frame -> Bool
onTheWay section f = section <= f.player.checkpoint + 1

-- | How something looks that comes and goes. Where looks overlap, the later ones are drawn over the earlier ones.
data Look = Look
  { role :: Role
  , fields :: [Field]
  -- ^ Of its paint.
  , geometry :: Geometry
  , middle :: Vec
  , size :: Vec
  , opacity :: Double
  , order :: Int
  , spread :: Double
  -- ^ How much it grows when it goes, as a share of its size.
  , flying :: Double
  -- ^ How much of its opacity it starts to go with.
  , rate :: Double
  -- ^ How many times faster than in 0.45 s it comes and goes.
  , wanted :: Frame -> Bool
  }

-- | A look with nothing special about it: when it is wanted, all of it is there, and it flies apart when it goes.
plain :: Role -> Geometry -> Vec -> Vec -> (Frame -> Bool) -> Look
plain role geometry middle size wanted = Look{fields = [], opacity = 1, order = 0, spread = 1.2, flying = 1, rate = 1, ..}

-- | An orb: gray, and coloured while it is active.
orbLooks :: Paints -> Int -> Orb -> [Look]
orbLooks paints number o = [orb Gray 0 (onTheWay o.orbSection), orb lit 0.3 (\f -> orbActive f.player o)]
  where
    lit = if o.orbKind == Refresh then Blue else Purple
    -- The player is inside it when it goes, and has to see where to go next. So only the colour flies.
    orb role flying wanted = (plain role paints.sphere o.orbCentre (V3 r r r) (\f -> wanted f && Set.notMember number f.player.collected)){flying}
    r = o.orbRadius

-- | One place of the crystal: gray, and yellow while it is there.
crystalLooks :: Paints -> Crystal -> [Look]
crystalLooks paints c = [crystal Gray (onTheWay c.crystalTurn.turnCheckpoint), crystal Yellow (\f -> c.crystalPos `elem` f.crystals)]
  where
    crystal role wanted = (plain role paints.crystalShape c.crystalPos (V3 0.45 0.75 0.45) wanted){rate = 1.3}

-- | The circle and the wall of a checkpoint: gray once the player has reached it, green as the next one, and aqua as the one after.
checkpointLooks :: Paints -> Int -> Checkpoint -> [Look]
checkpointLooks paints number c =
  [ circle Gray 0.25 (<= 0)
  , wall Gray 0.55 (== 0)
  , circle Green 0.85 (== 1)
  , wall Green 0.9 (== 1)
  , throughWalls (wall Green 0.5 (== 1))
  , circle Aqua 0.5 (== 2)
  , wall Aqua 0.55 (== 2)
  ]
  where
    circle = part paints.circle [] 0.03 1
    wall = part paints.wall ["alphaMap" := paints.wallFade] 0.245 0.49
    part geometry fields height tall role opacity ahead =
      let usual = plain role geometry (c.cpCentre + height *^ up) (V3 c.cpRadius tall c.cpRadius) (\f -> ahead (number - f.player.checkpoint))
       in usual{fields, opacity, spread = 0, rate = checkpointSpeed}
    -- Players have to know where to land. It shows only where something is in front of it (GreaterDepth). It is blended, but
    -- drawn with what is solid (CustomBlending) and after it, so that the wand can be drawn over it.
    throughWalls l = l{fields = ["depthFunc" := (6 :: Int), "transparent" := False, "blending" := (5 :: Int)] ++ l.fields, order = 1}

-- * Dissolving

-- | A mesh that fades out while it grows when it goes, and shrinks into place when it comes.
data Dissolve = Dissolve {mesh :: Object, look :: Look, presence :: Presence}

-- | How much of a mesh is there, from 0 to 1, whether it goes, and its rotation.
data Presence = Presence {here :: Double, leaving :: Bool, spin :: Quaternion}
  deriving stock (Eq)

-- | How many times faster checkpoints dissolve and send out waves than other things.
checkpointSpeed :: Double
checkpointSpeed = 1.5

-- | Adds a mesh to a branch, that isn't there yet.
dissolving :: Paints -> Object -> Look -> IO Dissolve
dissolving paints branch l = do
  mesh <- newMesh l.geometry =<< scattering (paints.colour l.role) l.fields
  setOrder mesh l.order
  place mesh Nothing
  add branch mesh
  pure Dissolve{mesh, look = l, presence = Presence 0 True mempty}

-- | Moves a level's dissolves on to a time, by some seconds.
comeAndGo :: Double -> Double -> Frame -> LevelView -> IO LevelView
comeAndGo time dt f v
  | v.settled == asked = pure v
  | otherwise = do
      zipWithM_ (\was d -> when (was.presence /= d.presence) (showDissolve d)) v.dissolves dissolves
      pure v{dissolves, reached, settled = if map (.presence) dissolves == map (.presence) v.dissolves then asked else Nothing}
  where
    asked = Just (f.player.checkpoint, f.player.collected, f.crystals, f.target, (.gaTime) <$> f.player.ga)
    -- A reached checkpoint sends out waves; going back to an earlier one doesn't.
    reached = case compare f.player.checkpoint (fst v.reached) of
      GT -> (f.player.checkpoint, time)
      LT -> (f.player.checkpoint, -1000)
      EQ -> v.reached
    -- Lists are lazy: what a frame leaves uncomputed would keep the frame before it, and
    -- so all of them, in memory.
    dissolves = let ds = map (fade f dt) v.dissolves in foldr seq ds ds

-- | Some seconds later.
fade :: Frame -> Double -> Dissolve -> Dissolve
fade f dt d = d{presence = Presence{here = clamp01 (d.presence.here + if leaving then -step else step), leaving, spin}}
  where
    leaving = not (d.look.wanted f)
    step = d.look.rate * dt / 0.45
    spin = if Just d.look.middle == aimedAt f then crystalSpin f d.look.middle else mempty

showDissolve :: Dissolve -> IO ()
showDissolve Dissolve{mesh, look = l, presence = Presence{here, leaving, spin}} = do
  place mesh (still{at = l.middle, turn = spin, size = (1 + l.spread * (1 - here * here)) *^ l.size} <$ guard (here > 0))
  setOpacity mesh shown
  -- Only what is solid hides what is behind it and drawn later, such as kill zones.
  setDepthWrite mesh (shown >= 1)
  -- The second pass makes three.js look up the shader again, twice a frame. What is
  -- solid doesn't need it, nor what doesn't fly: it is flat or has no depth.
  setSinglePass mesh (shown >= 1 || l.spread == 0)
  where
    shown = l.opacity * if leaving then l.flying * here * here else here

-- | The active crystal that GA flies to, or would.
aimedAt :: Frame -> Maybe Vec
aimedAt f = mfilter (`elem` f.crystals) f.target

-- * Building blocks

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
  sheer colour (["forceSinglePass" := True, "alphaTest" := (0.001 :: Double), "stencilWrite" := True, "stencilFunc" := (517 :: Int), "stencilZPass" := (7681 :: Int)] ++ fields)

-- | Adds a see-through mesh that never adds up with others of the same order, nor with itself:
-- where they overlap, only the nearest shows. It hides what is behind it and drawn later.
addMerged :: Object -> Int -> Paint -> Geometry -> IO ()
addMerged branch order paint geo = do
  -- First the depth of all of them, but not where they fade: what is behind has to show there. As a
  -- copy it has the same shader, and so exactly the same depth.
  depth <- copyOf paint
  setField depth "defines" (paint ! "defines")
  setField depth "colorWrite" False
  setField depth "stencilWrite" False
  setField depth "depthWrite" True
  mapM_ (\field -> setField depth field (1 :: Double)) ["alphaTest", "opacity" :: MisoString]
  setField paint "stencilRef" order
  forM_ [(depth, order), (paint, order + 1)] $ \(m, turn) -> do
    mesh <- newMesh geo m
    setOrder mesh turn
    add branch mesh

setAttribute :: Geometry -> MisoString -> Int -> [Double] -> IO ()
setAttribute geo name itemSize xs = do
  attr <- new "Float32BufferAttribute" . (,itemSize) =<< floats xs
  call_ geo "setAttribute" (name, attr)

-- | A shape of convex polygons.
polygons :: [[Vec]] -> IO Geometry
polygons faces = do
  let tris = [[a, b, c] | a : rest <- faces, (b, c) <- zip rest (drop 1 rest)]
      -- UVs from world position (2 m per unit) along the face's dominant axis.
      uvs = concat [concatMap (project (abs (cross (b - a) (c - a)))) tri | tri@[a, b, c] <- tris]
      project n (V3 x y z)
        | n.y >= n.x && n.y >= n.z = [x / 2, -(z / 2)]
        | n.x >= n.z = [z / 2, y / 2]
        | otherwise = [x / 2, y / 2]
  geo <- new "BufferGeometry" ()
  setAttribute geo "position" 3 (concat [[x, y, z] | tri <- tris, V3 x y z <- tri])
  setAttribute geo "uv" 2 uvs
  -- Only because three.js's own shapes have them: without, it would compile more shaders.
  call_ geo "computeVertexNormals" ()
  pure geo

-- | The camera-facing glow around a crystal.
glowSprite :: Colour -> IO Object
glowSprite colour = do
  density <- radialMask [(0, 0.9), (0.3, 0.6), (1, 0)]
  paint <- new "SpriteMaterial" =<< object ["color" := colour, "alphaMap" := density, "depthWrite" := False, "transparent" := True]
  new "Sprite" [paint]

-- | A texture of densities from its middle (0) to its edge (1), and on to its corners.
radialMask :: [(Double, Double)] -> IO Texture
radialMask = densityMask (Canvas.createRadialGradient (128, 128, 0, 128, 128, 128))

-- | A texture of densities along a gradient, from 0 to 1.
densityMask :: Canvas.Canvas Canvas.Gradient -> [(Double, Double)] -> IO Texture
densityMask gradient stops = canvasTexture 256 256 $ do
  g <- gradient
  forM_ stops $ \(at, density) ->
    let grey = round (255 * density) in Canvas.addColorStop (at, rgba grey grey grey 1) g
  fillGradient g
  Canvas.fillRect (0, 0, 256, 256)

-- * Stars

-- | Stars this large, in metres.
makeStars :: Colour -> Double -> IO Object
makeStars colour size = do
  geo <- new "BufferGeometry" ()
  let random seed limits = randomRs limits (mkStdGen seed)
      star height angle = let across = sqrt (1 - height * height) in [across * cos angle, height, across * sin angle]
  setAttribute geo "position" 3 (concat (take 320 (zipWith star (random 2 (0.01, 1)) (random 3 (0, 2 * pi)))))
  paint <- new "PointsMaterial" =<< object ["color" := colour, "size" := size, "transparent" := True, "depthWrite" := False, "fog" := False]
  setField paint "defines" =<< object ["STARS" := True]
  new "Points" (geo, paint)

-- | The stars stay around the eye, so they seem endlessly far.
drawSky :: Object -> Frame -> Double -> IO ()
drawSky sky f time = do
  -- In the fog, so what is almost lost in it doesn't hide them.
  place sky (Just still{at = f.eye, size = 95})
  setOpacity sky time

-- * Rain

-- | All raindrops. The GPU moves them: a drop is only sent to it when it starts to fall,
-- with where and when it will hit a surface.
data Rain = Rain
  { drops :: Object
  , buffer :: JSVal
  -- ^ The numbers of each.
  }

-- | How many drops there are at a time, and how many start to fall in a second. Each
-- takes the place of the oldest.
dropCount, dropsPerSecond :: Int
dropCount = 1800
dropsPerSecond = 600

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
  Obj buffer <- new "InstancedInterleavedBuffer" . (,dropSize) =<< floats (replicate (dropSize * dropCount) (-1000)) -- Long gone.
  forM_ [("hit", 4, 0), ("surface", 3, 4), ("wind", 2, 7)] $ \(name, size, from) -> do
    Obj attribute <- new "InterleavedBufferAttribute" (buffer, size :: Int, from :: Int)
    call_ geo "setAttribute" (name :: MisoString, attribute)
  Obj time <- new "Uniform" [0 :: Double]
  Obj amount <- new "Uniform" [0 :: Double]
  Obj eyeSpeed <- new "Uniform" [[0, 0, 0] :: [Double]]
  uniforms <- object ["time" := time, "amount" := amount, "eyeSpeed" := eyeSpeed]
  defines <- object ["COLOUR" := glslColour colour, "SPEED" := show @MisoString dropSpeed]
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
  setOrder drops 1 -- Over the checkpoints' circles.
  pure Rain{..}

-- | How hard it rains, from 0 to 1, at a time. It swells and calms down about every 50 s, never twice the same.
swell :: Double -> Double
swell time = 0.5 - 0.3 * cos (0.13 * time) - 0.2 * cos (0.049 * time)

rainVertex :: MisoString
rainVertex =
  """
  uniform float time;
  uniform float amount;
  uniform vec3 eyeSpeed;
  attribute vec4 hit;
  attribute vec3 surface;
  attribute vec2 wind;
  varying vec2 vAt;
  varying float vDensity;
  flat varying int vPart;
  #include <fog_pars_vertex>

  void main() {
    vPart = int( position.z );
    vAt = position.xy;
    float since = time - hit.w;
    float random = fract( dot( hit.xz, vec2( 37.7, 91.3 ) ) );
    vec3 middle = hit.xyz;
    vec3 speed = vec3( wind.x, - SPEED, wind.y );
    // A falling drop is the streak that an eye sees in this many seconds: with the eye's own speed in it, it leans
    // and grows as the player flies through the rain.
    const float seen = 0.07;
    float seenAgo = 0.0;
    if ( vPart == 0 ) {
      // It goes into the surface from its lower end on.
      seenAgo = max( 0.5 * ( position.y + 1.0 ) * seen, since );
      middle += speed * ( since - seenAgo ) + eyeSpeed * seenAgo;
    }
    vec3 toEye = cameraPosition - middle;
    float away = length( toEye );
    // What is thinner than a pixel is drawn a pixel wide, but fainter.
    float pixel = away / ( projectionMatrix[ 1 ][ 1 ] * 540.0 );
    vec3 across = normalize( cross( surface, abs( surface.z ) < 0.9 ? vec3( 0.0, 0.0, 1.0 ) : vec3( 1.0, 0.0, 0.0 ) ) );
    vec3 along = cross( surface, across );
    vec3 right = normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) ); // Of the eye.
    vec3 at;

    if ( vPart == 0 ) {
      float size = 0.004 + 0.008 * fract( 17.0 * random );
      float width = clamp( size, pixel, 2.5 * pixel ); // A fine line also when it is close.
      vDensity = since < seen ? 0.5 * min( size / width, 1.0 ) : 0.0;
      at = middle + position.x * width * normalize( cross( speed - eyeSpeed, toEye ) + vec3( 1e-6, 0.0, 0.0 ) );
    } else if ( vPart == 1 ) {
      float age = since / 0.9;
      float left = 0.9 * ( 1.0 - age ) * ( 1.0 - age );
      float radius = 0.14 + 0.16 * random;
      vDensity = age > 0.0 && age < 1.0 && surface.y > 0.5 ? left : 0.0; // None on walls.
      radius *= sqrt( max( age, 0.0 ) );
      at = hit.xyz + 0.045 * surface + radius * ( position.x * across + position.y * along );
    } else {
      // Thrown off the surface and outward, and falling back.
      float angle = 1.5708 * ( position.z + 0.6 * sin( 40.0 * random + 9.0 * position.z ) );
      float up = 0.9 + 0.6 * fract( 7.0 * random + 0.37 * position.z );
      vec3 jump = since * ( 0.5 * ( cos( angle ) * across + sin( angle ) * along ) + up * surface ) - vec3( 0.0, 3.0 * since * since, 0.0 );
      vDensity = since > 0.0 && since < 0.5 && dot( jump, surface ) > 0.0 ? 0.8 : 0.0;
      at = hit.xyz + jump;
      float size = max( 0.011, pixel );
      vDensity *= 0.011 * 0.011 / ( size * size );
      at += size * ( position.x * right + position.y * normalize( cross( toEye, right ) ) );
    }
    vDensity *= smoothstep( 0.0, 0.1, amount - fract( 61.0 * random ) );
    // Gone before the fog starts, and not right in the player's face.
    vDensity *= smoothstep( 0.5, 4.0, away ) * ( 1.0 - smoothstep( 12.0, 25.0, away ) );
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
    float share = vPart == 0 ? smoothstep( -1.0, -0.8, vAt.y ) * max( 0.5 - 0.5 * vAt.y, 0.0 ) * max( 1.0 - vAt.x * vAt.x, 0.0 )
      : vPart == 1 ? ripple( from )
      : 1.0 - smoothstep( 0.5, 1.0, from );
    gl_FragColor = vec4( COLOUR, share * vDensity );
    #include <fog_fragment>
  }
  """

-- | Sends the drops to the GPU that started to fall since the last frame, and gives the next one. Without the ones before
-- (it is another level, somewhere else, or there was no rain), it sends all of them, in several frames, as they take a
-- while. In the menu it only starts to rain.
drawRain :: Rain -> Bool -> Frame -> Motion -> Double -> Maybe Int -> IO (Maybe Int)
drawRain r newLevel f was time next = do
  place r.drops (still <$ guard f.options.rain)
  setRain r.drops time (0.15 + 0.95 * swell time) was.eyeSpeed
  if f.options.rain then Just end <$ mapM_ send [start .. end - 1] else pure Nothing
  where
    send i = setDrop r.buffer (i `mod` dropCount) (raindrop f.eye.y lowest centre below i)
    latest = floor (time * fromIntegral dropsPerSecond)
    start = case next of
      Just n | not elsewhere -> max n (latest - dropCount)
      _none -> if f.picked then latest - dropCount else latest
    end = min latest (start + 200)
    elsewhere = newLevel || norm (f.eye - was.lastEye) > 3
    -- It takes about a second to come down to the player, who will be further by then.
    centre = if elsewhere then f.eye else f.eye + horizontal was.eyeSpeed
    -- Without a map, it falls on a ground that doesn't show.
    lowest = f.eye.y - (if f.picked then 40 else 1.6)
    below = [s.poly | f.picked, s <- f.level.solids, near (.x) s.poly, near (.z) s.poly]
    near axis p = axis p.polyMin < axis centre + reach && axis p.polyMax > axis centre - reach
    reach = rainReach + 10 -- The wind carries drops in from there.

-- | A drop that falls straight, with the wind there is when it starts, onto the first surface in its way.
raindrop :: Double -> Double -> Vec -> [Poly] -> Int -> Drop
raindrop eyeHeight lowest centre below i = Drop{hit = passes + fallen *^ speed, hitTime = started + max 0 (ahead + fallen), ..}
  where
    (u, g1) = uniformR (0, 1) (mkStdGen i)
    (v, _) = uniformR (0, 2 * pi) g1
    -- Where it passes the height of the eye, some seconds after it started. Denser close to the player.
    passes = withY eyeHeight centre + (rainReach * u ** 0.7) *^ V3 (cos v) 0 (sin v)
    ahead = 10 / dropSpeed
    started = fromIntegral i / fromIntegral dropsPerSecond
    wind = windAt started
    speed = wind - V3 0 dropSpeed 0
    (fallen, facing) = foldl' sooner ((eyeHeight - lowest) / dropSpeed, up) (mapMaybe (entry passes speed) below)
    sooner a b = if fst b < fst a then b else a

-- | It turns slowly and comes in gusts.
windAt :: Double -> Vec
windAt time = (2.2 + 1.3 * sin (0.7 * time) + 0.7 * sin (1.9 * time)) *^ V3 (cos (0.05 * time)) 0 (sin (0.05 * time))

-- * Waves

-- | A ring with a crest near its edge, that runs outward over the ground.
makeWave :: Colour -> IO Object
makeWave colour = do
  density <- radialMask [(0.6, 0), (0.8, 0.2), (0.92, 1), (1, 0)]
  geo <- shape "RingGeometry" [0.6, 1, 64]
  call_ geo "rotateX" [-(pi / 2) :: Double]
  ring <- newMesh geo =<< sheer colour ["alphaMap" := density]
  ring <$ setOrder ring 1 -- Over the checkpoint's circle.

-- | Shows a wave around a point on the ground some seconds after it started: it runs this far.
runWave :: Object -> Vec -> Double -> Double -> IO ()
runWave ring from reach seconds = do
  place ring (still{at = from + V3 0 0.04 0, size = V3 radius 1 radius} <$ guard (left > 0 && left < 1))
  setOpacity ring left
  where
    left = 1 - seconds / 0.7
    radius = reach * (1 - left * left)

-- * What players hold

-- | The leaf shows while a bhop is stored, and falls off when it is used.
data Held = Held {stick :: Object, beam :: Object, leaf :: Object}

-- | The wand's tip, and where the end of the wand points (it may be crooked), in the
-- wand's space.
data Tip = Tip {point :: Vec, along :: Vec}

-- | Where the wand is, seen from the camera. A narrow FOV zooms in, so the wand is held farther away, to stay as large
-- and in the same corner.
wandBase :: Frame -> Vec
wandBase f = V3 0.82 (-0.52) (0.15 - 1.04 / tan (f.options.fov * pi / 360))

wandLength :: Double
wandLength = 0.62

wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 (-0.52) 0.35 (-0.3)))

-- | The model that web/index.html loads (web/models/README.md), painted and scaled to
-- 'wandLength', with a beam that starts at its @Tip@ and a leaf: for one more player, in a scene or a branch.
makeWand :: (Role -> Colour) -> IO (Object -> IO Held, Tip)
makeWand colour = do
  -- 'await' is lazy.
  model <- evaluateWHNF =<< await =<< jsg "wand"
  call_ model "removeFromParent" ()
  call_ model "updateMatrixWorld" [True]
  marked <- call model "getObjectByName" ["Tip" :: MisoString]
  let ofTip (V3 x y z) = do
        p <- call marked "localToWorld" [new "Vector3" (x, y, z) :: IO Object]
        V3 <$> prop p "x" <*> prop p "y" <*> prop p "z"
  top <- ofTip 0
  ahead <- ofTip up
  modelScale <- model ! "scale"
  let scale = wandLength / norm top
  call_ modelScale "multiplyScalar" [scale]
  -- Of radius and length 1, and open. Stretched each frame.
  cylinder <- shape "CylinderGeometry" [1, 1, 1, 10, 1, 1]
  let newHeld parent = do
        stick <- new "Group" ()
        call_ stick "add" [call model "clone" () :: IO JSVal]
        paintAll stick =<< basic (colour Wood) ["transparent" := True]
        setOrder stick (-1) -- Before all else that is see-through, since it hides what is behind it.
        beam <- newMesh cylinder =<< sheer (colour Yellow) ["depthWrite" := True] -- Not under what is merged behind it.
        leaf <- makeLeaf (colour Green)
        mapM_ (add parent) [stick, beam, leaf]
        pure Held{..}
  pure (newHeld, Tip{point = scale *^ top, along = normalize (ahead - top)})

-- | With how much of it is there, from 0 to 1. The wand is gray while the run stands still.
drawHeld :: Scene3D -> Tip -> Double -> Held -> Frame -> Motion -> IO ()
drawHeld s tip there h f moves = do
  place h.stick (Just still{at = onWand f moves.hand 0, turn = f.view <> moves.hand})
  setColour h.stick (s.colour (if isJust f.player.skippedFrom then Gray else Wood))
  setOpacity h.stick there
  place h.beam (beamTo . fst <$> f.player.beam)
  setOpacity h.beam (0.8 * there)
  place h.leaf (leafPose f moves.leafNow <$ guard (moves.leafNow.fallen < 1))
  setOpacity h.leaf (there * (1 - moves.leafNow.fallen ^ (2 :: Int)))
  where
    start = onWand f moves.hand tip.point
    beamTo crystal = still{at = start + 0.5 *^ way, turn = fromUnitVectors up (normalize way), size = V3 0.035 (norm way) 0.035}
      where
        way = crystal - start

-- * Ghosts

-- | Another player: where their feet are, and what they see.
data Ghost = Ghost {name :: MisoString, feet :: Vec, sees :: Frame}

-- | All of it is in the figure.
data GhostView = GhostView {name :: MisoString, figure :: Object, trunk :: Object, held :: Held, tag :: Object, moves :: Motion}

makeGhost :: Scene3D -> Props -> Double -> Ghost -> IO GhostView
makeGhost s p time g = do
  figure <- new "Group" ()
  capsule <- shape "CapsuleGeometry" [playerRadius, standHeight - 2 * playerRadius]
  call_ capsule "translate" [0, standHeight / 2, 0]
  -- Its inside, which looks the same and still shows when the eye is in it.
  trunk <- newMesh capsule =<< sheer (s.colour Fg) ["side" := (1 :: Int)]
  letters <- canvasTexture 512 64 $ do
    Canvas.font "40px 'Google Sans', sans-serif"
    Canvas.textAlign Canvas.TextAlignCenter
    Canvas.fillStyle (Canvas.color white)
    Canvas.fillText (g.name, 256, 46)
  -- Equally large from everywhere, and it shows through walls and fog.
  ink <- new "SpriteMaterial" =<< object ["color" := s.colour Fg, "map" := letters, "depthTest" := False, "fog" := False, "sizeAttenuation" := False]
  tag <- new "Sprite" [ink :: Paint]
  mapM_ (add figure) [trunk, tag]
  held <- p.newHeld figure
  add s.scene figure
  pure GhostView{name = g.name, figure, trunk, held, tag, moves = motionless time}

-- | It fades from 2 m to 0.5 m away from the eye, so that it never hides where to go. Its wand moves as its player sees it.
drawGhost :: Scene3D -> Tip -> Double -> Vec -> GhostView -> Ghost -> IO GhostView
drawGhost s tip time eye v g = do
  place v.figure (still <$ guard (there > 0))
  place v.trunk (Just still{at = g.feet, size = V3 1 (tall / standHeight) 1})
  setOpacity v.trunk (0.5 * there)
  place v.tag (Just still{at = g.feet + (tall + 0.4) *^ up, size = V3 0.4 0.05 1})
  setOpacity v.tag there
  drawHeld s tip there v.held f moves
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

-- | A leaf 1 m long that points down from the origin.
makeLeaf :: Colour -> IO Object
makeLeaf green = do
  halves <- polygons [[V3 (side * x) (-y) (0.3 * x) | (x, y) <- [(0, 0), (0.17, 0.18), (0.25, 0.4), (0.18, 0.7), (0, 1)]] | side <- [1, -1]]
  leaf <- newMesh halves =<< sheer green ["side" := doubleSide, "forceSinglePass" := True]
  leaf <$ setOrder leaf 6 -- Over the waves and what is merged.

data LeafState = LeafState
  { bend :: Sway
  , from :: Vec
  -- ^ The leaf's root, seen from the eye.
  , falling :: Vec
  -- ^ How fast it falls, seen from the eye.
  , grown :: Double
  -- ^ From 0 to 1, or above that while it shrinks.
  , fallen :: Double
  -- ^ How much of its fall has passed, from 0 (still on the wand) to 1 (gone).
  }

-- | On top of the stick of web/models/wand.glb, just below its fork, in the wand's space.
leafRoot :: Vec
leafRoot = V3 0 0.275 (-0.05)

-- | Moves the leaf on by some seconds, from the eye in the last frame and where its root is
-- on the wand. It grows in 0.35 s and falls for 0.8 s. A bhop that comes back in the air is there at once, much too
-- large, and shrinks quickly.
moveLeaf :: Double -> Frame -> Vec -> Vec -> LeafState -> LeafState
moveLeaf dt f eyeWas root was
  | f.player.bhopStored && was.fallen > 0 = LeafState{bend = resting root, from = root - f.eye, falling = 0, grown = if f.player.grounded then 0 else 4, fallen = 0}
  | f.player.bhopStored = was{bend = swaying leafSway dt root was.bend, from = root - f.eye, grown}
  | otherwise = was{falling, from = was.from + step *^ falling, fallen = min 1 (was.fallen + step / 0.8)}
  where
    step = min 0.05 dt
    grown
      | was.grown > 1 = 1 + (was.grown - 1) * exp (-(step / 0.07))
      | otherwise = min 1 (was.grown + step / 0.35)
    -- Mostly carried along with the player, or it would be gone at once.
    falling = was.falling + step *^ (V3 0 (-3) 0 - 0.25 *^ speedOf dt eyeWas f.eye - 2 *^ was.falling)

leafPose :: Frame -> LeafState -> Pose
leafPose f l = still{at = f.eye + l.from, turn = leant (rotate hanging (V3 0 (-1) 0)) l.bend <> hanging <> flutter, size = V3 long long long}
  where
    long = 0.15 * l.grown
    hanging = f.view <> strike f <> axisAngle (V3 0 0 1) (pi + 0.1)
    -- It turns over as it falls.
    flutter = axisAngle (V3 0 0 1) (2 * l.fallen + 0.6 * sin (8 * l.fallen))

-- * What moves

-- | What moves by itself in every level, at the time of a frame, in seconds.
data Motion = Motion
  { time :: Double
  , lastEye :: Vec
  , eyeSpeed :: Vec
  -- ^ Smoothed.
  , aim :: Quaternion
  -- ^ The wand's rotation toward the target.
  , swayNow :: Sway
  -- ^ Of the whole wand, in the world.
  , hand :: Quaternion
  -- ^ The wand's rotation, seen from the camera.
  , leafNow :: LeafState
  }

motionless :: Double -> Motion
motionless time = Motion{time, lastEye = 0, eyeSpeed = 0, aim = wandRest, swayNow = resting 0, hand = wandRest, leafNow}
  where
    leafNow = LeafState{bend = resting 0, from = 0, falling = 0, grown = 0, fallen = 1}

advance :: Tip -> Double -> Frame -> Motion -> Motion
advance tip time f was = Motion{lastEye = f.eye, ..}
  where
    dt = time - was.time
    eyeSpeed = was.eyeSpeed + min 1 (10 * dt) *^ (speedOf dt was.lastEye f.eye - was.eyeSpeed)
    -- The tip points at the crystal, not the whole wand, which is crooked.
    aimed = maybe wandRest (\b -> aiming tip.point tip.along wandRest (rotate (conjugate f.view) (b - f.eye) - wandBase f)) f.target
    aim = between was.aim aimed 0.25
    steady = strike f <> aim
    along = rotate (f.view <> steady) up
    swayNow = swaying wandSway dt (f.eye + rotate f.view (wandBase f) + wandLength *^ along) was.swayNow
    hand = conjugate f.view <> leant along swayNow <> f.view <> steady <> axisAngle (V3 0 0 1) (snd (wiggleOf f))
    leafNow = moveLeaf dt f was.lastEye (onWand f hand leafRoot) was.leafNow

-- * Drawing

-- | Also draws one of the previews, if they show. There may be none yet. Hidden ones are drawn once, so that they don't
-- come back in the colours of the last scene.
draw :: Scene3D -> Bool -> [Preview] -> Frame -> IO ()
draw s previewsShow previews f = do
  old <- readIORef s.drawn
  window <- windowSize
  lens <- (window,f.options.fov,) <$> pixelRatio
  when (old.lens /= lens) $ call_ (jsg "window") "fitRenderer" [s.renderer] >> setLens s.camera window f.options.fov
  time <- (/ 1000) <$> Miso.FFI.now
  place s.camera (Just still{at = f.eye, turn = f.view})
  nextDrop <- drawRain s.rainfall (f.picked && Just f.levelNumber /= ((.shown) <$> old.levelView)) f old.motion time old.nextDrop
  -- One step a frame, so that the menu stays smooth.
  let allDrawn = all (\p -> any (Set.member p.canvasId . (.drawnOnce)) old.album) previews
  shown <- if previewsShow || not allDrawn then Just <$> turnPage s previews old.album else pure Nothing
  -- What playing needs, once all previews are there, so that a map starts fast.
  wandLoaded <- isReady . Obj =<< jsg "wand"
  when (wandLoaded && any ((/= "") . (.open)) old.album) $ void s.props
  ready <- isReady s.scene
  let marked a = if ready then a{drawnOnce = Set.insert a.open a.drawnOnce} else a
      now = old{lens, album = (marked <$> shown) `mplus` old.album, nextDrop}
  writeIORef s.drawn =<< if f.picked then drawLevel s f time now else pure now{motion = old.motion{time, lastEye = f.eye}}
  when ready $ do
    forM_ shown $ \a -> uncurry (renderTo s.renderer a.sheet) previewSize a.stage a.lookout =<< toJSVal a.open
    render s.renderer s.scene s.camera

-- | Moves everything but the rain on from what the last frame drew.
drawLevel :: Scene3D -> Frame -> Double -> Drawn -> IO Drawn
drawLevel s f time old = do
  p <- s.props
  let was = old.motion
      motion = advance p.tip time f was
  lv <- comeAndGo time (time - was.time) f =<< levelFor s f old.levelView
  drawSky p.sky f time
  forM_ (f.level.checkpoints !? f.player.checkpoint) $ \c ->
    forM_ (zip p.checkpointWaves [0, 0.2]) $ \(wave, late) ->
      runWave wave c.cpCentre (2.2 * c.cpRadius) (checkpointSpeed * (time - snd lv.reached) - late)
  -- It keeps up with the player, who would outrun it.
  let (ground, sinceBhop) = fromMaybe (0, 1) f.bhop
  runWave p.bhopWave (withY ground f.eye) 6 sinceBhop
  -- The outline of an ellipsoid: tall from the side, round from above and below.
  let glowAt crystal = still{at = crystal, size = V3 1.9 (norm (V3 (2.5 * x) (1.9 * y) (2.5 * z))) 1}
        where
          V3 x y z = normOr up (f.eye - crystal)
  place p.halo (glowAt <$> aimedAt f)
  drawHeld s p.tip 1 p.held f motion
  wayView <- wayFor s f old.wayView
  known <-
    if map (.name) old.ghosts == map (.name) f.others
      then pure old.ghosts
      else do
        forM_ old.ghosts (dispose . (.figure))
        mapM (makeGhost s p time) f.others
  ghosts <- zipWithM (drawGhost s p.tip time f.eye) known f.others
  pure old{levelView = Just lv, wayView, ghosts, motion}

-- | For a picture this large, with a FOV.
setLens :: Object -> (Int, Int) -> Double -> IO ()
setLens camera (w, h) fov = do
  setField camera "fov" (360 / pi * atan (9 / 16 * tan (fov * pi / 360)))
  setField camera "aspect" (fromIntegral w / fromIntegral h :: Double)
  call_ camera "updateProjectionMatrix" ()

-- * Previews

-- | A map's preview: the id of the page's canvas that shows it, and what is on it at a time.
data Preview = Preview {canvasId :: MisoString, sees :: Frame, seconds :: Double}

-- | All previews are drawn in one scene, that shows one map at a time.
data Album = Album
  { stage :: Object
  , lookout :: Object
  -- ^ Its camera.
  , sheet :: JSVal
  -- ^ What it is drawn on.
  , stars :: Object
  , starts :: Map MisoString Object
  -- ^ The meshes of the maps' first sections, by the ids of their canvases.
  , open :: MisoString
  -- ^ The one that shows, if any.
  , drawnOnce :: Set MisoString
  -- ^ The canvases that show this scene.
  }

-- | Readies the album for the preview after the one that was drawn last. Before that, in frames of their own, it makes the
-- album and what is new in it.
turnPage :: Scene3D -> [Preview] -> Maybe Album -> IO Album
turnPage s previews = \case
  Nothing -> makeAlbum s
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
          drawSky album.stars p.sees p.seconds
        pure album{open = maybe "" ((.canvasId) . fst) (listToMaybe ready)}

makeAlbum :: Scene3D -> IO Album
makeAlbum s = do
  (stage, lookout) <- foggy s.colour
  setLens lookout previewSize 73
  colours <- object ["samples" := (4 :: Int), "stencilBuffer" := True, "colorSpace" := ("srgb" :: MisoString), "internalFormat" := ("RGBA8" :: MisoString)]
  Obj sheet <- new "WebGLRenderTarget" (fst previewSize, snd previewSize, colours)
  -- So that three.js draws the same colours as on the screen, with the same shaders.
  setField sheet "isXRRenderTarget" True
  stars <- makeStars (s.colour Stars) 0.18
  add stage stars
  compile s.renderer stage lookout stage
  pure Album{stage, lookout, sheet, stars, starts = Map.empty, open = "", drawnOnce = mempty}

-- | The size of a preview's canvas.
previewSize :: (Int, Int)
previewSize = (480, 270)

makeStart :: Scene3D -> Album -> Preview -> IO Object
makeStart s album p = do
  start <- new "Group" ()
  paints <- s.paints
  dissolves <- buildLevel paints start emptyLevel (startOf p.sees.level)
  mapM_ (showDissolve . fade p.sees 1000) dissolves
  add album.stage start
  compile s.renderer start album.lookout album.stage
  place start Nothing
  pure start

-- | A level with only the checkpoints, crystals and orbs that show at its start.
startOf :: Level -> Level
startOf l = l{checkpoints = take 3 l.checkpoints, crystals = [c | c <- l.crystals, c.crystalTurn.turnCheckpoint <= 1], orbs = [o | o <- l.orbs, o.orbSection <= 1]}
