{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Draws the level with three.js. Solids are drawn from the polygons the physics
-- collides with ('polyFaces'). Camera, wand and beam placement is computed with
-- "Mparkour.Math"; three.js only gets the results. The colours are from "Mparkour.Scheme".
module Render (
  Scene3D,
  Frame (..),
  installShaders,
  setup,
  close,
  draw,
) where

import Control.Monad (forM, forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (isPrefixOf)
import Data.Set (Set)
import Data.Set qualified as Set
import Grain (extendChunk, glslColour, grained, grainedSprite, installGrain, scattering, setGrain, shaded, shadedAlong, twinkle)
import Miso.CSS.Color (rgba)
import Miso.Canvas qualified as Canvas
import Miso.DSL (FromJSVal (..), JSVal, ToJSVal (..), isUndefined, jsg, setField, (!))
import Miso.String (MisoString, fromMisoString)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Scheme
import System.Random (mkStdGen, randomRs)
import Three (BufferGeometry (..), CanvasTexture, DirectionalLight (..), Fog (..), Group (..), HemisphereLight (..), Mesh, MeshBasicMaterial (..), MeshLambertMaterial (..), Object3D, PerspectiveCamera, Points (..), PointsMaterial (..), Scene (..), Sprite (..), SpriteMaterial (..), WebGLRenderer (..), new, newMesh, newPerspectiveCamera, setOffset, setPosition, setQuaternion, setRepeat, setScale, (.=))
import Three qualified
import Web hiding (new, setAttribute)
import Web qualified

data Scene3D = Scene3D
  { colour :: Role -> Colour
  , renderer :: WebGLRenderer
  , scene :: Scene
  , camera :: PerspectiveCamera
  , wand :: Wand
  , beam :: Mesh
  -- ^ A stretched cylinder from the wand's tip to the beamed crystal.
  , bhopWave :: Wave
  , leaf :: Leaf
  , stars :: Stars
  , size :: IORef (Int, Int)
  , levelView :: IORef (Maybe LevelView)
  , noiseSet :: IORef (Maybe (Int, Bool))
  -- ^ The level whose materials have the noise setting, and that setting.
  , drawnAt :: IORef Double
  -- ^ When the last frame was drawn, in seconds.
  }

-- | The meshes of one level, in one group so a reload can replace them.
data LevelView = LevelView
  { shown :: Int
  , meshes :: Group
  , orbs :: [Dissolve]
  , checkpointViews :: [[CheckpointView]]
  , crystalViews :: [CrystalView]
  , waves :: [Wave]
  , reached :: IORef (Int, Double)
  -- ^ The checkpoint the player is at, and when they reached it, in seconds.
  }

-- | One of the places the crystal can be.
data CrystalView = CrystalView
  { at :: Vec
  , body :: Group
  -- ^ Holds the rest, to wiggle and spin together.
  , inactive :: Mesh
  -- ^ Gray, behind the active one while that comes or goes.
  , active :: Dissolve
  , halo :: Sprite
  -- ^ The target glow.
  }

-- | A checkpoint in one of its colours. Each checkpoint has all of them, so that one
-- can dissolve into another.
data CheckpointView = CheckpointView
  { role :: Role
  , circle :: Dissolve
  , wall :: Dissolve
  , mask :: Maybe CanvasTexture
  -- ^ Of the aqua circle: 'draw' stretches it to spread the aqua over the circle.
  }

data Frame = Frame
  { level :: Level
  , levelNumber :: Int
  -- ^ Changes when a new level replaces the old one.
  , eye :: Vec
  , yaw :: Double
  , pitch :: Double
  , crystals :: [Vec]
  -- ^ The active ones: yellow, the others gray.
  , target :: Maybe Vec
  -- ^ Where GA is flying, or would if pressed.
  , beamed :: Maybe Vec
  , checkpoint :: Int
  , collected :: Set Int
  , sinceGa :: Maybe Double
  -- ^ Seconds since GA started (the wand and the crystal wiggle).
  , bhop :: Maybe (Double, Double)
  -- ^ The height of the ground at the last bhop, and the seconds since.
  , bhopStored :: Bool
  -- ^ The leaf on the wand is there.
  , gaReady :: Bool
  -- ^ GA is available: the wand's tip glows.
  , noise :: Bool
  -- ^ Draw with the noise ("Grain"), or smoothly.
  }

-- | Call it once, before anything is drawn.
installShaders :: IO ()
installShaders = installGrain >> extendChunk "map_fragment" (<> gridFragment)

setup :: (Role -> Colour) -> JSVal -> IO Scene3D
setup colour canvas = do
  -- Made here to ask for a fast GPU and a desynchronized canvas.
  ctx <-
    call canvas "getContext" . ("webgl2" :: MisoString,)
      =<< object ["antialias" := True, "desynchronized" := True, "powerPreference" := ("high-performance" :: MisoString)]
  renderer <- new WebGLRenderer "WebGLRenderer" =<< object ["canvas" := canvas, "context" := ctx]
  dpr <- get (jsg "window") "devicePixelRatio"
  call_ renderer "setPixelRatio" [min 1.5 (dpr :: Double)]

  scene <- new Scene "Scene" ()
  setField scene "background" =<< new Three.Color "Color" [colour Bg]
  setField scene "fog" =<< new Fog "Fog" (colour Bg, fogNear, fogFar)
  -- The ground of a light scheme would be brighter than white.
  let light = if colour Bg > colour Fg then 0.8 else 1 :: Double
  hemi <- new HemisphereLight "HemisphereLight" (0xfbf1c7 :: Int, 0xa89984 :: Int, 2.6 * light)
  sun <- new DirectionalLight "DirectionalLight" (0xfbf1c7 :: Int, 1.4 * light)
  setPosition sun (V3 0.4 1 0.25)
  add scene hemi
  add scene sun

  camera <- newPerspectiveCamera 80 (16 / 9) 0.05 fogFar

  add scene camera
  wand <- makeWand colour
  add camera wand.group
  beam <- makeBeam (colour Yellow)
  add scene beam
  bhopWave <- makeWave (colour Green)
  add scene (fst bhopWave)
  leaf <- makeLeaf (colour Green)
  add scene leaf.blade
  stars <- makeStars (colour Fg)
  add scene stars.sky

  size <- newIORef (0, 0)
  levelView <- newIORef Nothing
  noiseSet <- newIORef Nothing
  drawnAt <- newIORef =<< seconds
  pure Scene3D{colour, renderer, scene, camera, wand, beam, bhopWave, leaf, stars, size, levelView, noiseSet, drawnAt}

-- | Frees the GPU's memory when the canvas is gone.
close :: Scene3D -> IO ()
close s = call_ s.renderer "forceContextLoss" ()

buildLevel :: (Role -> Colour) -> Int -> Level -> IO LevelView
buildLevel colour shown level = do
  group <- new Group "Group" ()
  -- One merged mesh per material.
  forM_ [minBound .. maxBound] $ \m -> do
    let faces = concat [polyFaces s.poly | s <- level.solids, s.material == m]
    unless (null faces) $ add group =<< polygonMesh faces =<< solidMaterial colour m
  forM_ level.killZones $ \k -> add group =<< polygonMesh (polyFaces k.poly) =<< basic (colour Red) 0.35
  crystalViews <- forM level.crystals $ \c -> do
    body <- new Group "Group" ()
    setPosition body c.crystalPos
    let crystal = polygonMesh (polyFaces (shapePoly (crystalShape 0)))
    inactive <- crystal =<< basic (colour Gray) 1
    active <- dissolving 1.2 1 (colour Yellow) crystal
    halo <- fst <$> glowSprite (colour Yellow)
    add body inactive
    add body active.mesh
    add body halo
    add group body
    pure CrystalView{at = c.crystalPos, body, inactive, active, halo}

  orbs <- forM level.orbs $ \o -> do
    -- The player is inside it, and has to see where to go next.
    orb <- dissolving 1.2 0.3 (case o.orbKind of Refresh -> colour Blue; RequiredFor _ -> colour Purple) (sphere o.orbCentre o.orbRadius)
    add group orb.mesh
    pure orb
  fade <- wallFade
  checkpointViews <- forM level.checkpoints $ \c -> forM [Green, Aqua, Gray] $ \role -> do
    let rim a = V3 (c.cpRadius * cos a) 0.03 (-(c.cpRadius * sin a))
    mask <- if role == Aqua then Just <$> radialMask [(0.7, 1), (0.95, 0)] else pure Nothing
    forM_ mask $ \m -> setOffset m 0.5 0.5
    circle <- dissolving 0 1 (colour role) $ \paint -> do
      forM_ mask $ setField paint "alphaMap"
      m <- polygonMesh [[rim (2 * pi * (i + 0.5) / 48) | i <- [0 .. 47]]] paint
      setPosition m c.cpCentre
      pure m
    wall <- dissolving 0 1 (colour role) $ \paint -> do
      setField paint "alphaMap" fade
      geo <- cylinder True c.cpRadius c.cpRadius 0.49 64
      m <- newMesh geo paint
      setPosition m c.cpCentre
      pure m
    forM_ [circle, wall] $ \d -> do
      (Three.depthWrite .= False) d.paint
      add group d.mesh
    pure CheckpointView{role, circle, wall, mask}
  waves <- mapM (makeWave . colour) [Green, Aqua]
  forM_ waves $ add group . fst
  reached <- newIORef (maxBound, 0)
  pure LevelView{shown, meshes = group, orbs, checkpointViews, crystalViews, waves, reached}

levelFor :: Scene3D -> Frame -> IO LevelView
levelFor s f =
  readIORef s.levelView >>= \case
    Just v | v.shown == f.levelNumber -> pure v
    old -> do
      forM_ old $ \v -> do
        call_ s.scene "remove" [v.meshes]
        dispose =<< toJSVal v.meshes
      v <- buildLevel s.colour f.levelNumber f.level
      add s.scene v.meshes
      writeIORef s.levelView (Just v)
      pure v

-- | Frees the GPU buffers of an object and its children (three.js doesn't).
dispose :: JSVal -> IO ()
dispose o = do
  forM_ ["geometry", "material" :: MisoString] $ \k -> do
    v <- o ! k
    missing <- isUndefined v
    unless missing (call_ v "dispose" ())
  mapM_ dispose =<< (get o "children" :: IO [JSVal])

-- | Fog starts at 'fogNear' metres and is fully thick at 'fogFar', where rendering stops.
fogNear, fogFar :: Double
fogNear = 40
fogFar = 120

-- * three.js constants

doubleSide :: Int
doubleSide = 2

-- * Building blocks

add :: (Object3D parent, Object3D child) => parent -> child -> IO ()
add parent child = call_ parent "add" . (: []) =<< toJSVal child

setVisible :: (Object3D o) => o -> Bool -> IO ()
setVisible o v = (Three.visible .= v) o

basic :: Int -> Double -> IO MeshBasicMaterial
basic colour opacity = grained =<< new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "transparent" := (opacity < 1), "opacity" := opacity]

-- | Each with the colours to show it in, the one it should look like, and the one
-- that sets how bright it is.
solidMaterial :: (Role -> Colour) -> Material -> IO MeshLambertMaterial
solidMaterial colour = \case
  Ground -> do
    m <- lambert (darkest : lightest : map colour [Bg, Bg1, Bg2, Bg3, Gray, Fg4, Fg]) ground ground
    defines <- m ! "defines"
    setField defines "USE_UV" True
    setField defines "GRID_LINE" (glslColour (colour Bg1))
    setField defines "GRID_STRONG_LINE" (glslColour (colour Bg2))
    pure m
  -- Only its own shades: the cream light would turn blue ones green.
  Slippery -> lambert [darkest, blend 0.25 slippery 0, slippery, blend 0.4 slippery lightest] slippery (blend (-0.4) slippery 0)
  where
    slippery = colour Slick
    ground = blend 0.5 (colour Bg) (colour Bg1)
    darkest = blend 0.25 (min (colour Bg) (colour Fg)) 0
    lightest = blend 0.5 (max (colour Bg) (colour Fg)) 0xffffff
    lambert :: [Colour] -> Colour -> Colour -> IO MeshLambertMaterial
    lambert palette looks paint = shadedAlong palette looks =<< new MeshLambertMaterial "MeshLambertMaterial" =<< object ["color" := paint, "flatShading" := True]

-- | The ground grid: a line every 2 m and a stronger one every 10 m. Computed for each
-- pixel, so it is sharp from any distance, and cheaper than a texture.
gridFragment :: MisoString
gridFragment =
  """
  #ifdef GRID_LINE
    // Across and along: in tiles of 10 m, then of 2 m, which start with a line.
    vec4 gridAt = vUv.xyxy * vec4( 1.0, -1.0, 5.0, -5.0 );
    const vec4 gridWidth = vec4( 0.0125, 0.0125, 0.03125, 0.03125 );
    // The share of the pixel that is line: the line up to its end minus the line
    // up to its start.
    vec4 gridPixel = max( fwidth( gridAt ), 1e-6 );
    vec4 gridStart = gridAt - 0.5 * gridPixel;
    vec4 gridEnd = gridAt + 0.5 * gridPixel;
    vec4 gridShare = ( ( floor( gridEnd ) - floor( gridStart ) ) * gridWidth
      + min( fract( gridEnd ), gridWidth ) - min( fract( gridStart ), gridWidth ) ) / gridPixel;
    diffuseColor.rgb = mix( diffuseColor.rgb, sRGBTransferEOTF( vec4( GRID_LINE, 1.0 ) ).rgb, max( gridShare.z, gridShare.w ) );
    diffuseColor.rgb = mix( diffuseColor.rgb, sRGBTransferEOTF( vec4( GRID_STRONG_LINE, 1.0 ) ).rgb, max( gridShare.x, gridShare.y ) );
  #endif

  """

-- | Gives a geometry's vertices an attribute of so many numbers each.
setAttribute :: BufferGeometry -> MisoString -> Int -> [Double] -> IO ()
setAttribute geo name itemSize xs = do
  attr <- new id "Float32BufferAttribute" . (,itemSize) =<< toJSVal xs
  call_ geo "setAttribute" (name, attr)

-- | A mesh of convex polygons, with flat face normals.
polygonMesh :: (Three.Material m) => [[Vec]] -> m -> IO Mesh
polygonMesh faces mat = do
  let tris = [(n, [a, b, c]) | face@(a : rest) <- faces, let n = faceNormal face, (b, c) <- zip rest (drop 1 rest)]
      coords (V3 x y z) = [x, y, z]
      positions = concat [concatMap coords vs | (_, vs) <- tris]
      normals = concat [concat (replicate 3 (coords n)) | (n, _) <- tris]
      -- UVs from world position (10 m per unit) along the face's dominant axis.
      uvs = concat [project n v | (n, vs) <- tris, v <- vs]
      project n (V3 x y z)
        | abs n.y >= abs n.x && abs n.y >= abs n.z = [x / 10, -(z / 10)]
        | abs n.x >= abs n.z = [z / 10, y / 10]
        | otherwise = [x / 10, y / 10]
  geo <- new BufferGeometry "BufferGeometry" ()
  forM_ [("position", 3, positions), ("normal", 3, normals), ("uv", 2, uvs)] $ \(name, itemSize, xs) -> setAttribute geo name itemSize xs
  call_ geo "computeBoundingSphere" ()
  newMesh geo mat
  where
    faceNormal (a : b : c : _) = normalize (cross (b - a) (c - a))
    faceNormal _ = up

sphere :: (Three.Material m) => Vec -> Double -> m -> IO Mesh
sphere centre r mat = do
  geo <- new BufferGeometry "SphereGeometry" (r, 32 :: Int, 20 :: Int)
  m <- newMesh geo mat
  setPosition m centre
  pure m

-- | A cylinder on the origin: bottom and top radius, height, sides.
cylinder :: Bool -> Double -> Double -> Double -> Int -> IO BufferGeometry
cylinder open bottom top height sides = do
  geo <- new BufferGeometry "CylinderGeometry" (top, bottom, height, sides, 1 :: Int, open)
  call_ geo "translate" (0 :: Double, height / 2, 0 :: Double)
  pure geo

-- | The camera-facing glow around a crystal and on the wand's tip.
glowSprite :: Colour -> IO (Sprite, SpriteMaterial)
glowSprite colour = do
  density <- canvasTexture 128 128 $ do
    g <- Canvas.createRadialGradient (64, 64, 0, 64, 64, 64)
    densityStops [(0, 0.9), (0.3, 0.6), (1, 0)] g
    fillGradient g
    Canvas.fillRect (0, 0, 128, 128)
  mat <- grainedSprite =<< new SpriteMaterial "SpriteMaterial" =<< object ["color" := colour, "alphaMap" := density, "depthWrite" := False, "transparent" := True]
  sprite <- new Sprite "Sprite" [mat]
  pure (sprite, mat)

-- | Densities as the greys of an alpha map.
densityStops :: [(Double, Double)] -> Canvas.Gradient -> Canvas.Canvas ()
densityStops stops g = forM_ stops $ \(at, density) ->
  let grey = round (255 * density) in Canvas.addColorStop (at, rgba grey grey grey 1) g

-- | The densities of a checkpoint's wall, thinner toward the top.
wallFade :: IO CanvasTexture
wallFade = canvasTexture 4 64 $ do
  g <- Canvas.createLinearGradient (0, 0, 0, 64)
  densityStops [(0, 0.1), (1, 1)] g
  fillGradient g
  Canvas.fillRect (0, 0, 4, 64)

-- | The beam: a unit open cylinder, stretched each frame.
makeBeam :: Colour -> IO Mesh
makeBeam colour = do
  geo <- new BufferGeometry "CylinderGeometry" (1 :: Double, 1 :: Double, 1 :: Double, 10 :: Int, 1 :: Int, True)
  mat <- grained =<< new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "transparent" := True, "opacity" := (0.8 :: Double), "depthWrite" := False]
  m <- newMesh geo mat
  (Three.frustumCulled .= False) m
  setVisible m False
  pure m

-- * Stars

data Stars = Stars
  { sky :: Group
  -- ^ Stays around the eye, so the stars seem endlessly far.
  , twinkles :: [PointsMaterial]
  -- ^ Each paints some of the stars, all over the sky, which shimmer together.
  }

-- | Stars the size of the noise's grains, in the same places every time.
makeStars :: Colour -> IO Stars
makeStars colour = do
  sky <- new Group "Group" ()
  twinkles <- forM [1 .. 8] $ \seed -> do
    let random range = randomRs range . mkStdGen . (seed * 2 +)
        coords height angle = let across = sqrt (1 - height * height) in [across * cos angle, height, across * sin angle]
    geo <- new BufferGeometry "BufferGeometry" ()
    setAttribute geo "position" 3 (concat (take 40 (zipWith coords (random (0.01, 1) 0) (random (0, 2 * pi) 1))))
    paint <- new PointsMaterial "PointsMaterial" =<< object ["color" := colour, "transparent" := True, "sizeAttenuation" := False, "depthWrite" := False, "fog" := False]
    add sky =<< new Points "Points" (geo, paint)
    pure paint
  -- In the fog, so what is almost lost in it doesn't hide them.
  setScale sky (V3 95 95 95)
  pure Stars{sky, twinkles}

-- * Dissolving

-- | A mesh that scatters into flying grains when it goes, and gathers from them when
-- it comes.
data Dissolve = Dissolve
  { mesh :: Mesh
  , paint :: MeshBasicMaterial
  , spread :: Double
  -- ^ How far the grains fly, as a share of the mesh's size.
  , flying :: Double
  -- ^ The share of its grains that fly off when it goes.
  , presence :: IORef Presence
  }

-- | How much of a mesh is there, from 0 to 1, and its opacity when all of it is.
data Presence = Presence {here :: Double, density :: Double}
  deriving stock (Eq)

-- | How long it takes to scatter or gather, in seconds.
dissolveTime :: Double
dissolveTime = 0.45

-- | Makes a mesh of a colour that isn't there yet.
dissolving :: Double -> Double -> Int -> (MeshBasicMaterial -> IO Mesh) -> IO Dissolve
dissolving spread flying colour build = do
  -- The inside shows when the grains fly past the eye. Three.js draws it before the
  -- outside; in one pass they would cover each other in patches with the noise off.
  paint <- scattering =<< new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "transparent" := True, "side" := doubleSide]
  mesh <- build paint
  setVisible mesh False
  Dissolve mesh paint spread flying <$> newIORef (Presence 0 0)

-- | Moves a mesh on toward an opacity, by the seconds since the last frame.
dissolve :: Double -> Double -> Dissolve -> IO ()
dissolve dt opacity d = do
  old <- readIORef d.presence
  let new'
        | opacity <= 0 = old{here = old.here `approach` 0}
        | old.here <= 0 = Presence (0 `approach` 1) opacity
        | otherwise = Presence (old.here `approach` 1) (old.density `approach` opacity)
  when (new' /= old) $ do
    writeIORef d.presence new'
    setVisible d.mesh (new'.here > 0)
    let grains = if opacity > 0 then new'.here else d.flying * new'.here * new'.here
    let shown = grains * new'.density
    (Three.opacity .= shown) d.paint
    -- The second pass makes three.js look up the shader again, twice a frame. What is
    -- solid doesn't need it, nor what doesn't fly: it is flat or has no depth.
    (Three.forceSinglePass .= (shown >= 1 || d.spread == 0)) d.paint
    let scale = 1 + d.spread * (1 - new'.here * new'.here)
    setScale d.mesh (V3 scale scale scale)
  where
    approach from to = from + max (-step) (min step (to - from))
    step = dt / dissolveTime

-- * Waves

-- | How long a wave runs, in seconds, and how far, in checkpoint radii.
waveTime, waveReach :: Double
waveTime = 0.7
waveReach = 2.2

-- | How long the wave of a bhop runs, in seconds, and how far, in metres.
bhopTime, bhopReach :: Double
bhopTime = 0.7
bhopReach = 6

type Wave = (Mesh, MeshBasicMaterial)

-- | A ring of noise with a crest near its edge, that runs outward over the ground.
makeWave :: Int -> IO Wave
makeWave colour = do
  density <- radialMask [(0.6, 0), (0.8, 0.2), (0.92, 1), (1, 0)]
  paint <- grained =<< new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "alphaMap" := density, "transparent" := True, "depthWrite" := False]
  geo <- new BufferGeometry "RingGeometry" (0.6 :: Double, 1 :: Double, 64 :: Int)
  call_ geo "rotateX" [-(pi / 2) :: Double]
  ring <- newMesh geo paint
  setField ring "renderOrder" (1 :: Int) -- Over the checkpoint's circle.
  setVisible ring False
  pure (ring, paint)

-- | Shows a wave around a point on the ground: its radius now, and how much of its
-- time has passed (0 to 1; it is hidden outside that).
runWave :: Wave -> Vec -> Double -> Double -> IO ()
runWave (ring, paint) from radius t = do
  setVisible ring (t > 0 && t < 1)
  setPosition ring (from + V3 0 0.04 0)
  setScale ring (V3 radius 1 radius)
  (Three.opacity .= (1 - t)) paint

-- | Densities from the middle (0) to the edge (1) of a texture, and on to its corners.
radialMask :: [(Double, Double)] -> IO CanvasTexture
radialMask stops = canvasTexture 256 256 $ do
  g <- Canvas.createRadialGradient (128, 128, 0, 128, 128, 128)
  densityStops stops g
  fillGradient g
  Canvas.fillRect (0, 0, 256, 256)

-- * The wand

-- | A branchy stick with a glowing tip (or 'wandModel'), in camera space.
data Wand = Wand
  { group :: Group
  , wiggle :: Group
  -- ^ Shakes when a GA starts.
  , tip :: Sprite
  -- ^ The tip glow; the beam starts here.
  , tipMaterial :: SpriteMaterial
  , tipOverMaterial :: SpriteMaterial
  -- ^ The part of the glow that is drawn over the wand.
  , tipAt :: IORef Vec
  -- ^ The tip, in the wand's space.
  , tipAlong :: IORef Vec
  -- ^ Where the end of the wand points, in the wand's space: it may be crooked.
  , turn :: IORef Quaternion
  , sway :: IORef Sway
  -- ^ Of the whole wand, in the world.
  , glow :: IORef Double
  }

-- | Where the wand is held, in camera space.
wandBase :: Vec
wandBase = V3 0.82 (-0.52) (-0.55)

wandLength :: Double
wandLength = 0.62

-- | How wide the tip's glow is.
tipSize :: Double
tipSize = 0.2

-- | How much of the tip's glow gets through the wand.
tipOverShare :: Double
tipOverShare = 0.5

-- | The wand's rotation with no target.
wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 0.3 (-0.17) (-0.85) - wandBase))

makeWand :: (Role -> Colour) -> IO Wand
makeWand colour = do
  wood <- shaded (map (colour . fst) roles) (colour Wood) =<< new MeshLambertMaterial "MeshLambertMaterial" =<< object ["color" := colour Wood, "flatShading" := True]
  let stick r0 r1 len = (`newMesh` wood) =<< cylinder False r0 r1 len 6
  group <- new Group "Group" ()
  wiggle <- new Group "Group" ()
  add group wiggle
  main <- stick 0.02 0.009 wandLength
  add wiggle main
  branch <- stick 0.007 0.003 (norm (leafRoot - V3 0 0.2 0))
  setPosition branch (V3 0 0.2 0)
  setQuaternion branch (fromUnitVectors up (normalize (leafRoot - V3 0 0.2 0)))
  add main branch
  forM_ [(0.42, -0.8, 0.1), (0.5, 0.5, 0.07)] $ \(y, angle, len) -> do
    twig <- stick 0.007 0.003 len
    setPosition twig (V3 0 y 0)
    rot <- twig ! "rotation"
    setField rot "z" (angle :: Double)
    setField rot "y" (y * 9)
    add main twig
  (tip, tipMaterial) <- glowSprite (colour Yellow)
  -- The wand hides the glow, which then shows over it again, but thinner: the light
  -- comes from inside. Both have the same grain, so they add up to one glow.
  (tipOver, tipOverMaterial) <- glowSprite (colour Yellow)
  setField tipOverMaterial "depthTest" False
  add tip tipOver
  setPosition tip (V3 0 wandLength 0)
  setVisible tip False
  add main tip
  setPosition group wandBase
  setQuaternion group wandRest
  wand <- Wand group wiggle tip tipMaterial tipOverMaterial <$> newIORef (V3 0 wandLength 0) <*> newIORef up <*> newIORef wandRest <*> newIORef (Sway 0 0 0 0) <*> newIORef 0
  background $ do
    models <- modelList
    when ("wand.glb" `elem` models) $
      useModel wand wood main
        `orElse` call_ (jsg "console") "warn" [wandModel <> " didn't load, so the wand is the built-in stick." :: MisoString]
  pure wand

-- | The models the site has (listed by web/build-site.sh).
modelList :: IO [MisoString]
modelList =
  ( do
      response <- await =<< call (jsg "window") "fetch" ["models/list.json" :: MisoString]
      fromJSValUnchecked =<< await =<< call response "json" ()
  )
    `orElse` pure []

-- | A Blender wand (glTF binary), used instead of the fallback stick. It points up
-- (+Z in Blender); the glow and beam start at the first object named @Tip*@
-- (any case), else the top. It is scaled to 'wandLength' and painted like the stick.
wandModel :: MisoString
wandModel = "models/wand.glb"

-- | Loads 'wandModel' in place of the stick. Throws on failure.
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
      box <- new id "Box3" ()
      call_ box "setFromObject" [model]
      V3 lx _ lz <- vec3 =<< box ! "min"
      V3 hx hy hz <- vec3 =<< box ! "max"
      pure (V3 ((lx + hx) / 2) hy ((lz + hz) / 2))
  end <- concatMap (filter (\p -> norm (p - tipAt) < norm tipAt / 5)) <$> mapM vertices parts
  let len = norm tipAt
      -- From the middle of the last fifth of the wand to its tip. Without anything
      -- there to go by, from the hand to the tip.
      along = tipAt - sum end ^/ fromIntegral (max 1 (length end))
      scale = if len > 1e-6 then wandLength / len else 1
  scaleField <- model ! "scale"
  call_ scaleField "setScalar" [scale]
  call_ wand.wiggle "add" [model]
  add wand.wiggle wand.tip
  setPosition wand.tip (scale *^ tipAt)
  writeIORef wand.tipAt (scale *^ tipAt)
  writeIORef wand.tipAlong . normOr up $ if null end || norm along < 0.02 * len then tipAt else along
  call_ wand.wiggle "remove" . (: []) =<< toJSVal stick

-- | Where the vertices of a mesh are in the world. None for other objects.
vertices :: JSVal -> IO [Vec]
vertices o = do
  other <- isUndefined =<< o ! "isMesh"
  if other
    then pure []
    else do
      positions <- (! "position") =<< (! "attributes") =<< o ! "geometry"
      count :: Int <- get positions "count"
      forM [0 .. count - 1] $ \i -> do
        p <- new id "Vector3" ()
        call_ p "fromBufferAttribute" (positions, i)
        world <- o ! "matrixWorld"
        vec3 =<< call p "applyMatrix4" [world]

descendants :: JSVal -> IO [JSVal]
descendants o = do
  children :: [JSVal] <- fromJSValUnchecked =<< o ! "children"
  (o :) . concat <$> mapM descendants children

-- * Swaying

-- | Something on a spring that leans as it is moved.
data Sway = Sway
  { place :: Vec
  , speed :: Vec
  -- ^ Smoothed, since frames are never evenly spaced.
  , lean :: Vec
  -- ^ How far its end is from where it rests, in its own lengths.
  , leaning :: Vec
  }

-- | How a leaf leans, as an acceleration, from its speed and acceleration: air drags
-- it back for as long as it moves, and it swings around loosely.
leafSway :: Vec -> Vec -> Sway -> Vec
leafSway v _ s = (-150) *^ (0.045 *^ v + s.lean) - 10 *^ s.leaning

-- | The wand is heavy and held in a hand: air does nothing to it, but it lags behind
-- when the hand speeds up, stops or turns, and the hand brings it back slowly.
wandSway :: Vec -> Vec -> Sway -> Vec
wandSway _ a s = (-0.3) *^ a - 60 *^ s.lean - 12 *^ s.leaning

-- | Moves it on by the seconds since the last frame, to where it is now.
swaying :: (Vec -> Vec -> Sway -> Vec) -> Double -> Vec -> Sway -> Sway
swaying how dt now was = Sway now speed (was.lean + step *^ leaning) leaning
  where
    step = max 0.001 (min 0.05 dt)
    change = min 1 (20 * step) *^ (speedOf dt was.place now - was.speed)
    speed = was.speed + change
    leaning = was.leaning + step *^ how speed (change ^/ step) was

-- | The speed between two points, up to 20 m/s, so that a respawn isn't a jolt.
speedOf :: Double -> Vec -> Vec -> Vec
speedOf dt a b = v ^* min 1 (20 / max 1 (norm v))
  where
    v = (b - a) ^/ max 0.001 dt

-- | The rotation of something that points along a direction and leans.
leant :: Vec -> Sway -> Quaternion
leant along sway = fromUnitVectors along (normOr along (along + sway.lean))

-- * The leaf

-- | A leaf on the wand while a bhop is stored. It leans away from where it
-- moves, on a spring, and falls off when the bhop is used.
data Leaf = Leaf
  { blade :: Group
  , halves :: [MeshBasicMaterial]
  , growth :: CanvasTexture
  -- ^ Slides along the leaf to show it from its root to its tip.
  , state :: IORef LeafState
  }

data LeafState = LeafState
  { bend :: Sway
  , eyeWas :: Vec
  , from :: Vec
  -- ^ The leaf's root, seen from the eye.
  , falling :: Vec
  -- ^ How fast it falls, seen from the eye.
  , grown :: Double
  -- ^ From 0 to 1.
  , fallen :: Double
  -- ^ How much of its fall has passed, from 0 (still on the wand) to 1 (gone).
  }

-- | On top of the stick of 'wandModel', just before it forks, in the wand's space.
leafRoot :: Vec
leafRoot = V3 0 0.275 (-0.05)

leafLength :: Double
leafLength = 0.15

-- | How long the leaf takes to grow, and to fall, in seconds.
growTime, fallTime :: Double
growTime = 0.35
fallTime = 0.8

-- | A leaf that points down from the origin, in two greens.
makeLeaf :: Colour -> IO Leaf
makeLeaf green = do
  blade <- new Group "Group" ()
  setField blade "renderOrder" (2 :: Int) -- Over the waves.
  growth <- canvasTexture 4 64 $ do
    g <- Canvas.createLinearGradient (0, 64, 0, 0)
    densityStops [(0.4, 1), (0.6, 0)] g
    fillGradient g
    Canvas.fillRect (0, 0, 4, 64)
  -- 'polygonMesh' has 10 m to a texture unit. The leaf is as long as 0.4 of the texture.
  setRepeat growth 0 (-(4 / leafLength))
  halves <- forM [(1, green), (-1, blend 0.2 green 0)] $ \(side, colour) -> do
    paint <- grained =<< new MeshBasicMaterial "MeshBasicMaterial" =<< object ["color" := colour, "alphaMap" := growth, "transparent" := True, "depthWrite" := False, "side" := doubleSide, "forceSinglePass" := True]
    let edge = [(0, 0), (0.17, 0.18), (0.25, 0.4), (0.18, 0.7), (0, 1)]
    add blade =<< polygonMesh [[leafLength *^ V3 (side * x) (-y) (0.3 * x) | (x, y) <- edge]] paint
    pure paint
  state <- newIORef (LeafState (Sway 0 0 0 0) 0 0 0 0 1)
  pure Leaf{blade, halves, growth, state}

-- | Moves the leaf on by a time: whether it is on the wand, the eye, where its root
-- is on the wand, and its rotation when it is still.
moveLeaf :: Leaf -> Double -> Bool -> Vec -> Vec -> Quaternion -> IO ()
moveLeaf leaf dt held eye root still = do
  was <- readIORef leaf.state
  let step = min 0.05 dt
      now
        | held && was.fallen > 0 = LeafState (Sway root 0 0 0) eye (root - eye) 0 0 0
        | held = was{bend = swaying leafSway dt root was.bend, eyeWas = eye, from = root - eye, grown = min 1 (was.grown + step / growTime)}
        | otherwise =
            -- Mostly carried along with the player, or it would be gone at once.
            let falling = was.falling + step *^ (V3 0 (-3) 0 - 0.25 *^ speedOf dt was.eyeWas eye - 2 *^ was.falling)
             in was{eyeWas = eye, falling, from = was.from + step *^ falling, fallen = min 1 (was.fallen + step / fallTime)}
      -- It turns over as it falls.
      flutter = axisAngle (V3 0 0 1) (2 * now.fallen + 0.6 * sin (8 * now.fallen))
  writeIORef leaf.state now
  setVisible leaf.blade (now.fallen < 1)
  setPosition leaf.blade (eye + now.from)
  setQuaternion leaf.blade (leant (rotate still (V3 0 (-1) 0)) now.bend <> still <> flutter)
  setOffset leaf.growth 0 (0.6 * (1 - now.grown))
  forM_ leaf.halves (Three.opacity .= 1 - now.fallen ^ (2 :: Int))

vec3 :: JSVal -> IO Vec
vec3 v = V3 <$> get v "x" <*> get v "y" <*> get v "z"

-- | Eases a value a quarter of the way toward a goal.
ease :: IORef a -> (a -> a -> Double -> a) -> a -> IO a
ease ref towards goal = atomicModifyIORef' ref (\v -> let v' = towards v goal 0.25 in (v', v'))

-- * Drawing

-- | The time since the page loaded.
seconds :: IO Double
seconds = (/ 1000) <$> (fromJSValUnchecked =<< call (jsg "performance") "now" ())

draw :: Scene3D -> Frame -> IO ()
draw s f = do
  w <- get (jsg "window") "innerWidth"
  h <- get (jsg "window") "innerHeight"
  old <- readIORef s.size
  when (old /= (w, h)) $ do
    writeIORef s.size (w, h)
    Three.setSize s.renderer w h
    setField s.camera "aspect" (fromIntegral w / fromIntegral h :: Double)
    call_ s.camera "updateProjectionMatrix" ()
    forM_ s.stars.twinkles $ \paint -> setField paint "size" (fromIntegral h / 500 :: Double)

  lv <- levelFor s f
  noiseWas <- readIORef s.noiseSet
  let noiseNow = Just (f.levelNumber, f.noise)
  when (noiseWas /= noiseNow) $ do
    writeIORef s.noiseSet noiseNow
    objects <- descendants =<< toJSVal s.scene
    forM_ objects $ \o -> do
      material <- o ! "material"
      none <- isUndefined material
      unless none (setGrain f.noise material)
  let view = look f.yaw f.pitch
  setPosition s.camera f.eye
  setQuaternion s.camera view

  time <- seconds
  dt <- (time -) <$> atomicModifyIORef' s.drawnAt (time,)

  forM_ (zip [0 ..] lv.orbs) $ \(i, orb) -> dissolve dt (if Set.member i f.collected then 0 else 1) orb
  -- A reached checkpoint sends out waves; going back to an earlier one doesn't.
  start <- atomicModifyIORef' lv.reached $ \(was, began) ->
    let start = case compare f.checkpoint was of GT -> time; LT -> -1000; EQ -> began
     in ((f.checkpoint, start), start)
  forM_ (zip3 [0 ..] f.level.checkpoints lv.checkpointViews) $ \(i, c, views) -> do
    let current = i == f.checkpoint
        ran = (time - start) / waveTime
        -- While the first wave crosses it, the green stays and the aqua spreads over
        -- it. Both have the same grains, so each grain changes colour.
        swapping = current && 0.7 * waveReach * ran < 1
        -- Next checkpoint bright, current softer, old ones gray with no wall.
        (role, opacity, wallOpacity)
          | i == f.checkpoint + 1 || swapping = (Green, 0.85, 0.9)
          | current = (Aqua, 0.5, 0.55)
          | i > f.checkpoint = (Green, 0.35, 0.4)
          | otherwise = (Gray, 0.25, 0)
    forM_ views $ \v -> do
      let showing = v.role == role || swapping && v.role == Aqua
      dissolve dt (if showing then opacity else 0) v.circle
      dissolve dt (if v.role == role then wallOpacity else 0) v.wall
      -- 'polygonMesh' has 10 m to a texture unit.
      let k = 5 / (c.cpRadius * waveReach * max 0.001 ran)
      when current $ forM_ v.mask $ \m -> setRepeat m k k
    when current $ forM_ (zip [0, 0.3] lv.waves) $ \(behind, wave) -> do
      let t = ran - behind
      runWave wave c.cpCentre (c.cpRadius * waveReach * t) t

  -- A bhop's wave bursts out and slows down. It keeps up with the player, who would
  -- outrun it.
  forM_ f.bhop $ \(ground, since) -> do
    let t = since / bhopTime
    runWave s.bhopWave (withY ground f.eye) (bhopReach * (1 - (1 - t) ^ (2 :: Int))) t

  -- The wand and the target crystal wiggle together when a GA starts.
  let left = maybe 0 (\t -> max 0 (1 - t / 0.45)) f.sinceGa
      wiggle = 0.3 * left * sin (20 * (1 - left))
      wiggled = axisAngle (V3 0 0 1) wiggle
  setQuaternion s.wand.wiggle wiggled
  let shimmer = twinkle time
  forM_ lv.crystalViews $ \c -> do
    let active = c.at `elem` f.crystals
        targeted = active && f.target == Just c.at
        toEye = normOr up (f.eye - c.at)
    -- 30% faster than the other dissolves.
    dissolve (1.3 * dt) (if active then 1 else 0) c.active
    there <- (.here) <$> readIORef c.active.presence
    setVisible c.inactive (there < 1)
    setVisible c.halo targeted
    -- The outline of an ellipsoid: tall from the side, round from above and below.
    setScale c.halo (V3 1.9 (norm (V3 (2.5 * toEye.x) (1.9 * toEye.y) (2.5 * toEye.z))) shimmer)
    -- It rocks about the line to the eye, so it looks the same from everywhere, and
    -- spins half a turn, which ends looking as it began. Its centre stays put.
    setQuaternion c.body $
      if targeted
        then axisAngle toEye (1.6 * wiggle) <> axisAngle up (pi * left ^ (3 :: Int))
        else mempty

  -- The wand casts a bhop: it strikes down at the ground and swings back in a loop.
  let cast = maybe 0 (\(_, t) -> max 0 (1 - t / 0.5)) f.bhop
      swing = sqrt (1 - cast)
      strike = axisAngle up (0.35 * cast * sin (2 * pi * swing)) <> axisAngle (V3 1 0 0) (-(0.9 * cast * sin (pi * swing)))
  glow <- ease s.wand.glow (\a b t -> a + (b - a) * t) (if f.gaReady then 1 else 0)
  (Three.opacity .= glow) s.wand.tipMaterial
  (Three.opacity .= glow * tipOverShare) s.wand.tipOverMaterial
  setVisible s.wand.tip (glow > 0.01)
  setScale s.wand.tip (V3 tipSize tipSize shimmer)

  setPosition s.stars.sky f.eye
  forM_ (zip [0 ..] s.stars.twinkles) $ \(i, paint) ->
    (Three.opacity .= 0.55 + 0.45 * sin (time * (0.7 + 0.1 * i) + 2 * i)) paint

  tipAt <- readIORef s.wand.tipAt
  tipAlong <- readIORef s.wand.tipAlong
  let toView p = rotate (conjugate view) (p - f.eye)
      -- The tip points at the crystal, not the whole wand, which is crooked.
      aim = maybe wandRest (\b -> aiming tipAt tipAlong wandRest (toView b - wandBase)) f.target
  steady <- (strike <>) <$> ease s.wand.turn slerp aim
  let along = rotate (view <> steady) up
      end = f.eye + rotate view wandBase + wandLength *^ along
  sway <- atomicModifyIORef' s.wand.sway (\was -> let now = swaying wandSway dt end was in (now, now))
  let turn = conjugate view <> leant along sway <> view <> steady
  setQuaternion s.wand.group turn
  -- Where a point of the wand is in the world.
  let onWand p = f.eye + rotate view (wandBase + rotate turn (rotate wiggled p))
  moveLeaf s.leaf dt f.bhopStored f.eye (onWand leafRoot) (view <> strike <> axisAngle (V3 0 0 1) (pi + 0.1))

  case f.beamed of
    Just b -> do
      let from = onWand tipAt
          d = b - from
          len = norm d
      setPosition s.beam (from + 0.5 *^ d)
      setScale s.beam (V3 0.035 len 0.035)
      setQuaternion s.beam (fromUnitVectors up (d ^/ len))
      setVisible s.beam True
    Nothing -> setVisible s.beam False

  Three.render s.renderer s.scene s.camera
