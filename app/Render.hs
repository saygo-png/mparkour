{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Draws the level with three.js, through the types of three.hs, miso's JS
-- DSL and the helpers in "Web". Every solid is drawn from the same polygons the physics collides with
-- ('polyFaces'), so what you see is what you hit.
--
-- Draw calls stay low: one merged mesh per solid material, one for all the
-- crystals, two grids on the ground, and one small mesh per orb, checkpoint and
-- marker.
--
-- Where things go in the view (the camera, the wand turning toward a crystal, the
-- beam from its tip) is worked out here in Haskell with "Mparkour.Math";
-- three.js only gets the results.
--
-- The palette is gruvbox dark.
module Render (
  Scene3D,
  Frame (..),
  setup,
  draw,
) where

import Control.Monad (forM, forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (isPrefixOf, (!?))
import Data.Set (Set)
import Data.Set qualified as Set
import Miso.CSS.Color (Color, hex, rgba)
import Miso.Canvas qualified as Canvas
import Miso.DSL (FromJSVal (..), JSVal, ToJSVal (..), isUndefined, jsg, setField, (!))
import Miso.DSL qualified as DSL
import Miso.String (MisoString, fromMisoString)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import THREE.BufferGeometry (BufferGeometry (..))
import THREE.CanvasTexture (CanvasTexture)
import THREE.Color qualified as Three
import THREE.DirectionalLight (DirectionalLight (..))
import THREE.EventDispatcher (EventDispatcher)
import THREE.Fog (Fog (..))
import THREE.Group (Group (..))
import THREE.HemisphereLight (HemisphereLight (..))
import THREE.Internal (new, (.=), (^.))
import THREE.Material qualified as Material
import THREE.Mesh (Mesh)
import THREE.Mesh qualified as Mesh
import THREE.MeshBasicMaterial (MeshBasicMaterial (..))
import THREE.MeshBasicMaterial qualified as MeshBasicMaterial
import THREE.MeshLambertMaterial (MeshLambertMaterial (..))
import THREE.Object3D (Object3D)
import THREE.Object3D qualified as Object3D
import THREE.PerspectiveCamera (PerspectiveCamera)
import THREE.PerspectiveCamera qualified as PerspectiveCamera
import THREE.Scene (Scene)
import THREE.Scene qualified as Scene
import THREE.Sprite (Sprite (..))
import THREE.SpriteMaterial (SpriteMaterial (..))
import THREE.WebGLRenderer (WebGLRenderer (..))
import THREE.WebGLRenderer qualified as WebGLRenderer
import Web hiding (new)
import Web qualified

-- three.hs leaves these out: a group and a sprite are objects in the scene too.
instance EventDispatcher Group

instance Object3D Group

deriving newtype instance ToJSVal Sprite

instance EventDispatcher Sprite

instance Object3D Sprite

data Scene3D = Scene3D
  { renderer :: WebGLRenderer
  , scene :: Scene
  , camera :: PerspectiveCamera
  , wand :: Wand
  , beam :: Mesh
  -- ^ The beam from the wand's tip to the beamed crystal: a stretched cylinder.
  , size :: IORef (Int, Int)
  , levelView :: IORef (Maybe LevelView)
  -- ^ The level's meshes, built when a frame first shows it.
  , fov :: IORef Double
  -- ^ The field of view now, in degrees: it widens with speed.
  }

-- | The meshes of one level, in one group, so a reloaded level can replace them.
data LevelView = LevelView
  { shown :: Int
  -- ^ The number of the level they were built from ('Frame'.levelNumber).
  , meshes :: Group
  , orbMeshes :: [Mesh]
  , checkpointViews :: [CheckpointView]
  , crystalMeshes :: [(Mesh, Sprite)]
  -- ^ Each crystal, and the soft glow shown around it when it is the target.
  , crystals :: [Vec]
  }

-- | A checkpoint's circle, and the short fading wall standing on its edge.
data CheckpointView = CheckpointView
  { circle :: MeshBasicMaterial
  , wall :: Mesh
  , wallMaterial :: MeshBasicMaterial
  }

-- | What one frame shows.
data Frame = Frame
  { level :: Level
  , levelNumber :: Int
  -- ^ Changes when a new level replaces the old one (a map reloaded in development).
  , eye :: Vec
  , yaw :: Double
  , pitch :: Double
  , target :: Maybe Int
  -- ^ The crystal GA would fly to.
  , beamed :: Maybe Int
  , checkpoint :: Int
  -- ^ The last checkpoint reached.
  , collected :: Set Int
  , sinceGa :: Maybe Double
  -- ^ Seconds since the current GA started: the wand wiggles.
  , gaReady :: Bool
  -- ^ GA is off cooldown and has a use left: the wand's tip glows.
  , speed :: Double
  -- ^ How fast the player moves (m/s): the field of view widens with it.
  }

-- | The field of view when standing still, and the most it widens (degrees).
baseFov, maxFovGain :: Double
baseFov = 80
maxFovGain = 10

-- | The speeds (m/s) where the widening starts (running) and is complete (GA flight).
fovSpeedFrom, fovSpeedTo :: Double
fovSpeedFrom = 5.5
fovSpeedTo = 17

-- | The field of view that goes with a speed: running is the base, GA speed the base plus 10 degrees.
fovFor :: Double -> Double
fovFor v = baseFov + maxFovGain * t * t * (3 - 2 * t)
  where
    t = max 0 (min 1 ((v - fovSpeedFrom) / (fovSpeedTo - fovSpeedFrom)))

-- | Sets up the renderer on the canvas. The level's meshes come with the first frame.
setup :: JSVal -> IO Scene3D
setup canvas = do
  -- The context is made here so it can ask for a fast GPU and a low-latency
  -- (desynchronized) canvas.
  ctx <-
    call canvas "getContext" . ("webgl2" :: MisoString,)
      =<< object ["antialias" := True, "desynchronized" := True, "powerPreference" := ("high-performance" :: MisoString)]
  renderer <- new WebGLRenderer "WebGLRenderer" =<< object ["canvas" := canvas, "context" := ctx]
  dpr <- get (jsg "window") "devicePixelRatio"
  call_ renderer "setPixelRatio" [min 1.5 (dpr :: Double)]

  scene <- Scene.new
  setField scene "background" =<< new Three.Color "Color" [bg]
  setField scene "fog" =<< new Fog "Fog" (bg, 70 :: Double, 280 :: Double)
  hemi <- new HemisphereLight "HemisphereLight" (0xfbf1c7 :: Int, bg, 2.0 :: Double)
  sun <- new DirectionalLight "DirectionalLight" (0xfbf1c7 :: Int, 1.4 :: Double)
  setPosition sun (V3 0.4 1 0.25)
  add scene hemi
  add scene sun

  camera <- PerspectiveCamera.new (baseFov, 16 / 9, 0.05, 1000)

  -- The wand is a child of the camera, so the camera joins the scene.
  add scene camera
  wand <- makeWand
  add camera wand.group
  beam <- makeBeam
  add scene beam

  size <- newIORef (0, 0)
  levelView <- newIORef Nothing
  fov <- newIORef baseFov
  pure Scene3D{renderer, scene, camera, wand, beam, size, levelView, fov}

-- | Builds the level's meshes into one group.
buildLevel :: Int -> Level -> IO LevelView
buildLevel shown level = do
  group <- new Group "Group" ()
  -- The level: one merged mesh per material, built from the collision polygons.
  forM_ [minBound .. maxBound] $ \m -> do
    let faces = concat [polyFaces s.poly | s <- level.solids, s.material == m]
    unless (null faces) $ add group =<< polygonMesh faces =<< solidMaterial m
  forM_ level.killZones $ \k -> add group =<< polygonMesh (polyFaces k.poly) =<< basic red 0.35
  -- The crystals: not solid, drawn from the same diamond the targeting aims at.
  -- One mesh per crystal (built around its centre, so it can wiggle in place),
  -- and a soft glow around it for when it is the target.
  let crystal = polyFaces (shapePoly (crystalShape (Crystal 0)))
  crystalMeshes <- forM level.crystals $ \b -> do
    m <- polygonMesh crystal =<< basic yellow 1
    setPosition m b.crystalPos
    glow <- crystalGlow
    setVisible glow False
    add m glow
    add group m
    pure (m, glow)

  orbMeshes <- forM level.orbs $ \o -> do
    m <- sphere o.orbCentre o.orbRadius =<< basic (case o.orbKind of Refresh -> blue; RequiredFor _ -> purple) 0.9
    add group m
    pure m
  -- Checkpoints: flat circles on the ground, the same circle the feet must land in.
  checkpointViews <- forM level.checkpoints $ \c -> do
    circle <- basic green 0.8
    (Material.depthWrite .= False) circle
    geo <- new BufferGeometry "CircleGeometry" (c.cpRadius, 48 :: Int)
    m <- Mesh.new (geo, circle)
    setPosition m (c.cpCentre + V3 0 0.03 0)
    setQuaternion m (axisAngle (V3 1 0 0) (-(pi / 2)))
    add group m
    (wall, wallMaterial) <- fadingWall c.cpRadius
    setPosition wall c.cpCentre
    add group wall
    pure CheckpointView{circle, wall, wallMaterial}
  pure LevelView{shown, meshes = group, orbMeshes, checkpointViews, crystalMeshes, crystals = map (.crystalPos) level.crystals}

-- | The view of the frame's level: the one already built, or a new one in place of the old.
levelFor :: Scene3D -> Frame -> IO LevelView
levelFor s f =
  readIORef s.levelView >>= \case
    Just v | v.shown == f.levelNumber -> pure v
    old -> do
      forM_ old $ \v -> do
        call_ s.scene "remove" [v.meshes]
        dispose =<< toJSVal v.meshes
      v <- buildLevel f.levelNumber f.level
      add s.scene v.meshes
      writeIORef s.levelView (Just v)
      pure v

-- | Frees the GPU buffers of an object's geometries and materials, and its
-- children's, which three.js doesn't do by itself.
dispose :: JSVal -> IO ()
dispose o = do
  forM_ ["geometry", "material" :: MisoString] $ \k -> do
    v <- o ! k
    missing <- isUndefined v
    unless missing (call_ v "dispose" ())
  mapM_ dispose =<< (get o "children" :: IO [JSVal])

-- * Gruvbox dark

bg, red, green, yellow, blue, purple, aqua, gray :: Int
bg = 0x282828
red = 0xfb4934
green = 0xb8bb26
yellow = 0xfabd2f
blue = 0x83a598
purple = 0xd3869b
aqua = 0x8ec07c
gray = 0x928374

-- * three.js constants

repeatWrapping, additiveBlending, doubleSide :: Int
repeatWrapping = 1000
additiveBlending = 2
doubleSide = 2

srgb :: MisoString
srgb = "srgb"

-- * Building blocks

add :: (Object3D parent, Object3D child) => parent -> child -> IO ()
add parent child = call_ parent "add" . (: []) =<< toJSVal child

setPosition :: (Object3D o) => o -> Vec -> IO ()
setPosition o (V3 x y z) = do
  p <- o ! "position"
  call_ p "set" (x, y, z)

setQuaternion :: (Object3D o) => o -> Quaternion -> IO ()
setQuaternion o (Quaternion w (V3 x y z)) = do
  q <- o ! "quaternion"
  call_ q "set" (x, y, z, w)

setScale :: (Object3D o) => o -> Vec -> IO ()
setScale o (V3 x y z) = do
  s <- o ! "scale"
  call_ s "set" (x, y, z)

setVisible :: (Object3D o) => o -> Bool -> IO ()
setVisible o v = (Object3D.visible .= v) o

basic :: Int -> Double -> IO MeshBasicMaterial
basic colour opacity = new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "transparent" := (opacity < 1), "opacity" := opacity]

solidMaterial :: Material -> IO MeshLambertMaterial
solidMaterial = \case
  -- Everything you can't stand on safely shows the floor's grid.
  Ground -> lambert 0xffffff . (: []) . ("map" :=) =<< gridTexture
  -- Smooth and plain: nothing to grip.
  Slippery -> lambert 0x83a598 []
  where
    lambert :: Int -> [Field] -> IO MeshLambertMaterial
    lambert colour extra = new MeshLambertMaterial "MeshLambertMaterial" =<< object (["color" := colour, "flatShading" := True] ++ extra)

-- | The ground's pattern, to show distance: one tile is 10 m (the UVs are
-- world x and z over 10), with a line every 2 m and a brighter one every 10 m.
-- Mipmaps and anisotropy keep it from shimmering in the distance.
gridTexture :: IO CanvasTexture
gridTexture = do
  tex <- canvasTexture 320 320 $ do
    fill "3c3836" [(0, 0, 320, 320)]
    fill "504945" (concat [[(i * 64, 0, 2, 320), (0, i * 64, 320, 2)] | i <- [0 .. 4]])
    fill "7c6f64" [(0, 0, 4, 320), (0, 0, 320, 4)]
  setField tex "wrapS" repeatWrapping
  setField tex "wrapT" repeatWrapping
  setField tex "anisotropy" (8 :: Int)
  setField tex "colorSpace" srgb
  pure tex
  where
    fill colour rects = do
      Canvas.fillStyle (Canvas.color (hex colour))
      mapM_ Canvas.fillRect rects

-- | A mesh of convex polygons (fanned into triangles), with flat face normals.
polygonMesh :: (Material.Material m) => [[Vec]] -> m -> IO Mesh
polygonMesh faces mat = do
  let tris = [(n, [a, b, c]) | face@(a : rest) <- faces, let n = faceNormal face, (b, c) <- zip rest (drop 1 rest)]
      coords (V3 x y z) = [x, y, z]
      positions = concat [concatMap coords vs | (_, vs) <- tris]
      normals = concat [concat (replicate 3 (coords n)) | (n, _) <- tris]
      -- Texture coordinates from the world position, one unit per 10 m,
      -- projected along the axis the face looks along most, so the grid
      -- lies square on walls as well as on the floor.
      uvs = concat [project n v | (n, vs) <- tris, v <- vs]
      project n (V3 x y z)
        | abs n.y >= abs n.x && abs n.y >= abs n.z = [x / 10, -(z / 10)]
        | abs n.x >= abs n.z = [z / 10, y / 10]
        | otherwise = [x / 10, y / 10]
  geo <- new BufferGeometry "BufferGeometry" ()
  forM_ [("position", 3, positions), ("normal", 3, normals), ("uv", 2, uvs)] $ \(name, itemSize, xs) -> do
    attr <- new id "Float32BufferAttribute" . (,itemSize :: Int) =<< toJSVal xs
    call_ geo "setAttribute" (name :: MisoString, attr)
  call_ geo "computeBoundingSphere" ()
  Mesh.new (geo, mat)
  where
    faceNormal (a : b : c : _) = normalize (cross (b - a) (c - a))
    faceNormal _ = up

sphere :: (Material.Material m) => Vec -> Double -> m -> IO Mesh
sphere centre r mat = do
  -- Finely tessellated: these are trigger volumes, drawn as the sphere they trigger on.
  geo <- new BufferGeometry "SphereGeometry" (r, 32 :: Int, 20 :: Int)
  m <- Mesh.new (geo, mat)
  setPosition m centre
  pure m

-- | A cylinder (tapered, maybe open-ended) standing on the origin: bottom and top radius, height, sides.
cylinder :: Bool -> Double -> Double -> Double -> Int -> IO BufferGeometry
cylinder open bottom top height sides = do
  geo <- new BufferGeometry "CylinderGeometry" (top, bottom, height, sides, 1 :: Int, open)
  call_ geo "translate" (0 :: Double, height / 2, 0 :: Double)
  pure geo

-- | A camera-facing sprite with a round glow: a radial gradient through the
-- given colour stops, drawn additively.
glowSprite :: [(Double, Color)] -> IO (Sprite, SpriteMaterial)
glowSprite stops = do
  tex <- canvasTexture 128 128 $ do
    g <- Canvas.createRadialGradient (64, 64, 0, 64, 64, 64)
    mapM_ (`Canvas.addColorStop` g) stops
    fillGradient g
    Canvas.fillRect (0, 0, 128, 128)
  setField tex "colorSpace" srgb
  mat <- new SpriteMaterial "SpriteMaterial" =<< object ["map" := tex, "blending" := additiveBlending, "depthWrite" := False, "transparent" := True]
  sprite <- new Sprite "Sprite" [mat]
  pure (sprite, mat)

-- | A faint yellow halo around a crystal, stretched vertically to match the
-- diamond. It depth-tests against the crystal, so it only shows around it.
crystalGlow :: IO Sprite
crystalGlow = do
  (s, _) <- glowSprite [(0, rgba 250 189 47 0.4), (0.3, rgba 250 189 47 0.22), (1, rgba 250 189 47 0)]
  setScale s (V3 1.9 2.5 1)
  pure s

-- | The wall of an open cylinder standing on a checkpoint's circle: the
-- circle's colour at the bottom, fading upward to 10%. Short, so it just marks the
-- circle when the ground is seen at a low angle.
fadingWall :: Double -> IO (Mesh, MeshBasicMaterial)
fadingWall radius = do
  fade <- canvasTexture 4 64 $ do
    g <- Canvas.createLinearGradient (0, 0, 0, 64)
    Canvas.addColorStop (0, hex "1a1a1a") g
    Canvas.addColorStop (1, hex "fff") g
    fillGradient g
    Canvas.fillRect (0, 0, 4, 64)
  geo <- cylinder True radius radius 0.49 64
  mat <- new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := green, "alphaMap" := fade, "transparent" := True, "depthWrite" := False, "side" := doubleSide]
  m <- Mesh.new (geo, mat)
  pure (m, mat)

-- | The beam: a unit open cylinder, stretched each frame from the wand's tip to the crystal.
makeBeam :: IO Mesh
makeBeam = do
  geo <- new BufferGeometry "CylinderGeometry" (1 :: Double, 1 :: Double, 1 :: Double, 10 :: Int, 1 :: Int, True)
  mat <- new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := yellow, "transparent" := True, "opacity" := (0.8 :: Double), "depthWrite" := False]
  m <- Mesh.new (geo, mat)
  (Object3D.frustumCulled .= False) m
  setVisible m False
  pure m

-- * The wand

-- | A branchy stick with a glowing tip, coming in from the bottom-right
-- corner of the view, or the model in 'wandModel' when the site has one. It
-- lives in the camera's space.
data Wand = Wand
  { group :: Group
  -- ^ The whole wand, at 'wandBase', turned by 'turn'.
  , wiggle :: Group
  -- ^ The part that shakes when a GA starts.
  , tip :: Sprite
  -- ^ The glow on the tip, shown while GA is ready. The beam starts here.
  , tipMaterial :: SpriteMaterial
  , tipAt :: IORef Vec
  -- ^ Where the tip is, in the wand's own space: the top of the stick, or
  -- the model's @Tip@.
  , turn :: IORef Quaternion
  , glow :: IORef Double
  -- ^ The tip glow's opacity: it fades in and out.
  }

-- | Where the wand is held, in the camera's space: just past the bottom-right corner.
wandBase :: Vec
wandBase = V3 0.82 (-0.52) (-0.55)

wandLength :: Double
wandLength = 0.62

-- | The wand's rotation with no target: reaching in toward the middle of the view.
wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 0.3 (-0.17) (-0.85) - wandBase))

makeWand :: IO Wand
makeWand = do
  wood <- new MeshLambertMaterial "MeshLambertMaterial" =<< object ["color" := (0x8f6a46 :: Int), "flatShading" := True]
  let stick r0 r1 len = Mesh.new . (,wood) =<< cylinder False r0 r1 len 6
  group <- new Group "Group" ()
  wiggle <- new Group "Group" ()
  add group wiggle
  main <- stick 0.02 0.009 wandLength
  add wiggle main
  forM_ [(0.3, 0.7, 0.12), (0.42, -0.8, 0.1), (0.5, 0.5, 0.07)] $ \(y, angle, len) -> do
    twig <- stick 0.007 0.003 len
    setPosition twig (V3 0 y 0)
    rot <- twig ! "rotation"
    setField rot "z" (angle :: Double)
    setField rot "y" (y * 9)
    add main twig
  (tip, tipMaterial) <- glowSprite [(0, rgba 255 236 170 1), (0.2, rgba 250 189 47 0.8), (0.5, rgba 250 189 47 0.25), (1, rgba 250 189 47 0)]
  setScale tip (V3 0.11 0.11 1)
  setPosition tip (V3 0 wandLength 0)
  setVisible tip False
  add main tip
  setPosition group wandBase
  setQuaternion group wandRest
  wand <- Wand group wiggle tip tipMaterial <$> newIORef (V3 0 wandLength 0) <*> newIORef wandRest <*> newIORef 0
  background $ do
    models <- modelList
    when ("wand.glb" `elem` models) $
      useModel wand wood main
        `orElse` call_ (jsg "console") "warn" [wandModel <> " didn't load, so the wand is the built-in stick." :: MisoString]
  pure wand

-- | The models the site has: web/build-site.sh lists them in models/list.json.
modelList :: IO [MisoString]
modelList =
  ( do
      response <- await =<< call (jsg "window") "fetch" ["models/list.json" :: MisoString]
      fromJSValUnchecked =<< await =<< call response "json" ()
  )
    `orElse` pure []

-- | A wand made in Blender, exported as glTF binary. When the site has one,
-- it takes the built-in stick's place.
--
-- The model is held at its origin and points up (+Z in Blender, +Y once
-- exported). The glow and the beam start at the first object whose name
-- starts with @Tip@ (any case, so Blender's @Tip.001@ counts; an empty, say),
-- or at the top of the model if it has none. The model is scaled so that its
-- tip is 'wandLength' from where it is held: its size in Blender doesn't
-- matter. It is painted the built-in stick's brown, whatever its colours in
-- Blender.
wandModel :: MisoString
wandModel = "models/wand.glb"

-- | Loads 'wandModel' and swaps it in for the stick. Throws when it can't.
useModel :: Wand -> MeshLambertMaterial -> Mesh -> IO ()
useModel wand wood stick = do
  loader <- Web.new "GLTFLoader" ()
  model <- (! "scene") =<< await =<< call loader "loadAsync" [wandModel]
  call_ model "updateMatrixWorld" [True]
  parts <- descendants model
  forM_ parts $ \o -> do
    mesh <- not <$> (isUndefined =<< o ! "isMesh")
    when mesh $ setField o "material" wood
  names <- mapM (`get` "name") parts
  tipAt <- case [o | (o, name) <- zip parts names, "tip" `isPrefixOf` map toLower (fromMisoString name)] of
    marker : _ -> do
      p <- call (marker ! "position") "clone" ()
      vec3 =<< call marker "getWorldPosition" [p]
    [] -> do
      box <- newThree "Box3" ()
      call_ box "setFromObject" [model]
      V3 lx _ lz <- vec3 =<< box ! "min"
      V3 hx hy hz <- vec3 =<< box ! "max"
      pure (V3 ((lx + hx) / 2) hy ((lz + hz) / 2))
  let len = norm tipAt
      scale = if len > 1e-6 then wandLength / len else 1
  scaleField <- model ! "scale"
  call_ scaleField "setScalar" [scale]
  call_ wand.wiggle "add" [model]
  -- The glow moves from the stick to the model's tip.
  add wand.wiggle wand.tip
  setPosition wand.tip (scale *^ tipAt)
  writeIORef wand.tipAt (scale *^ tipAt)
  call_ wand.wiggle "remove" . (: []) =<< toJSVal stick

-- | A three.js object and everything under it.
descendants :: JSVal -> IO [JSVal]
descendants o = do
  children :: [JSVal] <- fromJSValUnchecked =<< o ! "children"
  (o :) . concat <$> mapM descendants children

-- | A three.js object, for classes three.hs has no type for.
newThree :: (DSL.ToArgs args) => MisoString -> args -> IO JSVal
newThree name args = do
  constr <- jsg "THREE" >>= (! name)
  DSL.new constr args

-- | A three.js @Vector3@.
vec3 :: JSVal -> IO Vec
vec3 v = V3 <$> get v "x" <*> get v "y" <*> get v "z"

-- | Eases a value a quarter of the way toward a goal: the wand's motion and glow take a few frames.
ease :: IORef a -> (a -> a -> Double -> a) -> a -> IO a
ease ref towards goal = atomicModifyIORef' ref (\v -> let v' = towards v goal 0.25 in (v', v'))

-- * Drawing

draw :: Scene3D -> Frame -> IO ()
draw s f = do
  -- Follow the window size.
  w <- get (jsg "window") "innerWidth"
  h <- get (jsg "window") "innerHeight"
  old <- readIORef s.size
  when (old /= (w, h)) $ do
    writeIORef s.size (w, h)
    WebGLRenderer.setSize (w, h, True) s.renderer
    setField s.camera "aspect" (fromIntegral w / fromIntegral h :: Double)
    call_ s.camera "updateProjectionMatrix" ()

  -- The field of view follows the speed, a little late so it does not jitter.
  oldFov <- readIORef s.fov
  let newFov = oldFov + (fovFor f.speed - oldFov) * 0.1
  when (abs (newFov - oldFov) > 1e-3) $ do
    writeIORef s.fov newFov
    setField s.camera "fov" newFov
    call_ s.camera "updateProjectionMatrix" ()

  lv <- levelFor s f
  let view = look f.yaw f.pitch
  setPosition s.camera f.eye
  setQuaternion s.camera view

  forM_ (zip [0 ..] lv.orbMeshes) $ \(i, m) -> setVisible m (not (Set.member i f.collected))
  -- The next checkpoint is bright, the current one softer, the rest gray.
  -- Old ones are ground now: gray, with no wall.
  forM_ (zip [0 ..] lv.checkpointViews) $ \(i, cp) -> do
    let (colour, opacity, wallOpacity) =
          if
            | i == f.checkpoint + 1 -> (green, 0.85 :: Double, 0.9 :: Double)
            | i == f.checkpoint -> (aqua, 0.5, 0.55)
            | i > f.checkpoint -> (green, 0.35, 0.4)
            | otherwise -> (gray, 0.25, 0)
    forM_ [(cp.circle, opacity), (cp.wallMaterial, wallOpacity)] $ \(mat, o) -> do
      c <- mat ^. MeshBasicMaterial.color
      call_ c "setHex" [colour]
      (Material.opacity .= o) mat
    setVisible cp.wall (wallOpacity > 0)

  -- The wand wiggles for a moment when a GA starts, and the target's crystal
  -- wiggles with it, in step, as if the wand moved it.
  let wiggle = maybe 0 (\t -> if t < 0.45 then sin (t * 45) * 0.3 * (1 - t / 0.45) else 0) f.sinceGa
      crystal = (lv.crystals !?)
  wiggleRot <- s.wand.wiggle ! "rotation"
  setField wiggleRot "z" wiggle
  forM_ (zip [0 ..] lv.crystalMeshes) $ \(i, (m, glow)) -> do
    let targeted = f.target == Just i
    -- A faint glow appears around the target.
    setVisible glow targeted
    rot <- m ! "rotation"
    setField rot "z" (if targeted then wiggle * 1.6 else 0)

  -- The tip glows while GA is ready.
  glow <- ease s.wand.glow (\a b t -> a + (b - a) * t) (if f.gaReady then 1 else 0)
  (Material.opacity .= glow) s.wand.tipMaterial
  setVisible s.wand.tip (glow > 0.01)

  -- The wand turns to point at the target, or back to rest.
  let toView p = rotate (conjugate view) (p - f.eye)
      aim = maybe wandRest (\b -> fromUnitVectors up (normalize (toView b - wandBase))) (crystal =<< f.target)
  turn <- ease s.wand.turn slerp aim
  setQuaternion s.wand.group turn

  -- The beam, from the wand's tip to the beamed crystal.
  case crystal =<< f.beamed of
    Just b -> do
      tipAt <- readIORef s.wand.tipAt
      let tipInView = wandBase + rotate turn (rotate (axisAngle (V3 0 0 1) wiggle) tipAt)
          from = f.eye + rotate view tipInView
          d = b - from
          len = norm d
      setPosition s.beam (from + 0.5 *^ d)
      setScale s.beam (V3 0.035 len 0.035)
      setQuaternion s.beam (fromUnitVectors up (d ^/ len))
      setVisible s.beam True
    Nothing -> setVisible s.beam False

  WebGLRenderer.render (s.scene, s.camera) s.renderer
