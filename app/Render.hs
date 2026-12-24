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
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Grain (extendChunk, glslColour, grained, grainedSprite, installGrain, scattering, shaded, shadedAlong, twinkle)
import Miso.CSS.Color (rgba)
import Miso.Canvas qualified as Canvas
import Miso.DSL (FromJSVal (..), JSVal, ToJSVal (..), isUndefined, jsg, setField, (!))
import Miso.String (MisoString, fromMisoString)
import Mparkour.Config (fogFar)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Scheme
import System.Random (mkStdGen, randomRs, uniformR)
import Three (BufferGeometry (..), CanvasTexture, DirectionalLight (..), Fog (..), Group (..), HemisphereLight (..), InstancedBufferAttribute (..), Mesh, MeshBasicMaterial (..), MeshLambertMaterial (..), Object3D, PerspectiveCamera, Points (..), PointsMaterial (..), Scene (..), ShaderMaterial (..), Sprite (..), SpriteMaterial (..), Uniform (..), WebGLRenderer (..), new, newMesh, newPerspectiveCamera, setOffset, setPosition, setQuaternion, setRepeat, setScale, (.=))
import Three qualified
import Web hiding (new)
import Web qualified

data Scene3D = Scene3D
  { colour :: Role -> Colour
  , renderer :: WebGLRenderer
  , scene :: Scene
  , paints :: Paints
  , camera :: PerspectiveCamera
  , wand :: Wand
  , beam :: Mesh
  -- ^ A stretched cylinder from the wand's tip to the beamed crystal.
  , bhopWave :: Wave
  , checkpointWaves :: [Wave]
  , leaf :: Leaf
  , stars :: Stars
  , shower :: Rain
  , drawn :: IORef Drawn
  }

-- | What the last frame drew.
data Drawn = Drawn
  { size :: (Int, Int)
  , levelView :: Maybe LevelView
  , noisy :: Maybe Bool
  -- ^ The noise setting that the level's materials have, once they do.
  , motion :: Motion
  }

-- | The meshes of one level, in one group so a reload can replace them.
data LevelView = LevelView
  { shown :: Int
  , built :: Level
  -- ^ What there are meshes of. An infinite level grows.
  , meshes :: Group
  , dissolves :: [Dissolve]
  -- ^ The orbs, then each checkpoint's circle and wall in each of the
  -- 'checkpointRoles', so that one can dissolve into another.
  , crystalViews :: [CrystalView]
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

data Frame = Frame
  { level :: Level
  , levelNumber :: Int
  -- ^ Changes when a new level replaces the old one, but not when solids, crystals and
  -- checkpoints are added to the ends of the level's lists.
  , eye :: Vec
  , view :: Quaternion
  -- ^ The way the eye looks.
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
  , rain :: Maybe Double
  -- ^ How hard it rains, from 0 to 1, if it does.
  }

-- | Call it once, before anything is drawn.
installShaders :: IO ()
installShaders = do
  installGrain
  extendChunk "map_fragment" (<> gridFragment)
  extendChunk "fog_pars_vertex" (<> "#ifdef STARS\nattribute float twinkle;\nvarying float vTwinkle;\n#endif\n")
  extendChunk "fog_vertex" (<> "#ifdef STARS\nvTwinkle = twinkle;\n#endif\n")
  extendChunk "fog_pars_fragment" (<> "#ifdef STARS\nvarying float vTwinkle;\n#endif\n")
  extendChunk "fog_fragment" (starFragment <>)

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
  checkpointWaves <- mapM (makeWave . colour) [Green, Aqua]
  forM_ checkpointWaves $ add scene . fst
  leaf <- makeLeaf (colour Green)
  add scene leaf.blade
  stars <- makeStars (colour Fg)
  add scene stars.sky
  shower <- makeRain (blend 0.5 (colour Blue) (colour Fg))
  add scene shower.drops

  paints <- makePaints colour
  time <- seconds
  drawn <- newIORef Drawn{size = (0, 0), levelView = Nothing, noisy = Nothing, motion = motionless time}
  pure Scene3D{colour, renderer, scene, paints, camera, wand, beam, bhopWave, checkpointWaves, leaf, stars, shower, drawn}

-- | Frees the GPU's memory when the canvas is gone.
close :: Scene3D -> IO ()
close s = call_ s.renderer "forceContextLoss" ()

-- | What the meshes of all levels share, so that a new course or section doesn't have to
-- make it again.
data Paints = Paints
  { solid :: Material -> MeshLambertMaterial
  , killZone :: MeshBasicMaterial
  , crystalShape :: BufferGeometry
  , grayCrystal :: MeshBasicMaterial
  , yellowCrystal :: MeshBasicMaterial
  , glowing :: SpriteMaterial
  -- ^ The target glow.
  , orbPaint :: OrbKind -> MeshBasicMaterial
  , circles :: Int -> [MeshBasicMaterial]
  -- ^ Of a checkpoint, by its number, for each of the 'checkpointRoles'.
  , aquaMask :: Int -> CanvasTexture
  -- ^ Of the aqua one of these: 'draw' stretches it to spread the aqua over the circle.
  -- Checkpoints take turns with two, so that the last one keeps its own while it fades.
  , walls :: [MeshBasicMaterial]
  -- ^ For each of the 'checkpointRoles'.
  }

makePaints :: (Role -> Colour) -> IO Paints
makePaints colour = do
  ground <- solidMaterial colour Ground
  slippery <- solidMaterial colour Slippery
  killZone <- basic (colour Red) 0.35
  crystalShape <- polygons (polyFaces crystalPoly)
  grayCrystal <- basic (colour Gray) 1
  yellowCrystal <- scatterPaint (colour Yellow) []
  (_, glowing) <- glowSprite (colour Yellow)
  refresh <- scatterPaint (colour Blue) []
  required <- scatterPaint (colour Purple) []
  let circlesOf = do
        mask <- radialMask 256 [(0.7, 1), (0.95, 0)]
        setOffset mask 0.5 0.5
        (mask,) <$> forM checkpointRoles (\role -> scatterPaint (colour role) (["alphaMap" := mask | role == Aqua] ++ ["depthWrite" := False]))
  (evenMask, evenCircles) <- circlesOf
  (oddMask, oddCircles) <- circlesOf
  -- Thinner toward the top.
  wallFade <- linearMask [(0, 0.1), (1, 1)]
  walls <- forM checkpointRoles $ \role -> scatterPaint (colour role) ["alphaMap" := wallFade, "depthWrite" := False]
  forM_ [ground, slippery] Three.keep
  forM_ [killZone, grayCrystal] Three.keep
  Three.keep glowing
  Three.keep crystalShape
  forM_ [wallFade, evenMask, oddMask] Three.keep
  pure
    Paints
      { solid = \case Ground -> ground; Slippery -> slippery
      , killZone
      , crystalShape
      , grayCrystal
      , yellowCrystal
      , glowing
      , orbPaint = \case Refresh -> refresh; RequiredFor _ -> required
      , circles = \number -> if even number then evenCircles else oddCircles
      , aquaMask = \number -> if even number then evenMask else oddMask
      , walls
      }

-- | The meshes of a level, or of what was added to one after so many checkpoints.
buildLevel :: Paints -> Int -> Int -> Level -> IO LevelView
buildLevel paints before shown level = do
  group <- new Group "Group" ()
  -- One merged mesh per material.
  forM_ [minBound .. maxBound] $ \m -> do
    let faces = concat [polyFaces s.poly | s <- level.solids, s.material == m]
    unless (null faces) $ do
      shape <- polygons faces
      add group =<< newMesh shape (paints.solid m)
  forM_ level.killZones $ \k -> do
    shape <- polygons (polyFaces k.poly)
    add group =<< newMesh shape paints.killZone
  crystalViews <- forM level.crystals $ \c -> do
    body <- new Group "Group" ()
    setPosition body c.crystalPos
    inactive <- newMesh paints.crystalShape paints.grayCrystal
    active <- dissolving 1.2 1 paints.yellowCrystal paints.crystalShape
    halo <- new Sprite "Sprite" [paints.glowing]
    setVisible halo False
    add body inactive
    add body active.mesh
    add body halo
    add group body
    pure CrystalView{at = c.crystalPos, body, inactive, active, halo}

  orbs <- forM level.orbs $ \o -> do
    -- The player is inside it, and has to see where to go next.
    orb <- dissolving 1.2 0.3 (paints.orbPaint o.orbKind) =<< sphere o.orbRadius
    setPosition orb.mesh o.orbCentre
    add group orb.mesh
    pure orb
  checkpointDissolves <- forM (zip [before ..] level.checkpoints) $ \(number, c) -> do
    let rim a = V3 (c.cpRadius * cos a) 0.03 (-(c.cpRadius * sin a))
    circle <- polygons [[rim (2 * pi * (i + 0.5) / 48) | i <- [0 .. 47]]]
    wall <- cylinder True c.cpRadius c.cpRadius 0.49 64
    views <- forM (concat (zipWith (\circlePaint wallPaint -> [(circle, circlePaint), (wall, wallPaint)]) (paints.circles number) paints.walls)) $ \(shape, paint) -> dissolving 0 1 paint shape
    forM_ views $ \d -> do
      setPosition d.mesh c.cpCentre
      add group d.mesh
    pure views
  pure LevelView{shown, built = level, meshes = group, dissolves = orbs ++ concat checkpointDissolves, crystalViews}

-- | The meshes of the frame's level: the ones it has, with more for what was added to the
-- level, or new ones for a new level.
levelFor :: Scene3D -> Frame -> Maybe LevelView -> IO LevelView
levelFor s f = \case
  Just v | v.shown == f.levelNumber -> do
    let added :: (Level -> [a]) -> [a]
        added things = drop (length (things v.built)) (things f.level)
        extra = f.level{solids = added (.solids), crystals = added (.crystals), checkpoints = added (.checkpoints), orbs = [], killZones = []}
    if null extra.solids && null extra.checkpoints
      then pure v
      else do
        more <- buildLevel s.paints (length v.built.checkpoints) v.shown extra
        add v.meshes more.meshes
        Three.setGrain f.noise more.meshes
        pure v{built = f.level, dissolves = v.dissolves ++ more.dissolves, crystalViews = v.crystalViews ++ more.crystalViews}
  old -> do
    v <- buildLevel s.paints 0 f.levelNumber f.level
    add s.scene v.meshes
    -- Only now, so that three.js keeps the shaders that both use.
    forM_ old $ \o -> call_ s.scene "remove" [o.meshes] >> Three.dispose o.meshes
    pure v

-- | Fog starts at this many metres and is fully thick at 'fogFar', where rendering stops.
fogNear :: Double
fogNear = 40

-- * three.js constants

doubleSide :: Int
doubleSide = 2

-- * Building blocks

add :: (Object3D parent, Object3D child) => parent -> child -> IO ()
add parent child = call_ parent "add" . (: []) =<< toJSVal child

setVisible :: (Object3D o) => o -> Bool -> IO ()
setVisible o v = (Three.visible .= v) o

basic :: Colour -> Double -> IO MeshBasicMaterial
basic colour opacity = grained =<< basicMaterial ["color" := colour, "transparent" := (opacity < 1), "opacity" := opacity]

basicMaterial :: [Field] -> IO MeshBasicMaterial
basicMaterial fields = new MeshBasicMaterial "MeshBasicMaterial" =<< object fields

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
  attr <- new id "Float32BufferAttribute" . (,itemSize) =<< Three.floats xs
  call_ geo "setAttribute" (name, attr)

-- | A shape of convex polygons, with flat face normals.
polygons :: [[Vec]] -> IO BufferGeometry
polygons faces = do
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
  pure geo
  where
    faceNormal (a : b : c : _) = normalize (cross (b - a) (c - a))
    faceNormal _ = up

sphere :: Double -> IO BufferGeometry
sphere r = new BufferGeometry "SphereGeometry" (r, 32 :: Int, 20 :: Int)

-- | A cylinder on the origin: bottom and top radius, height, sides.
cylinder :: Bool -> Double -> Double -> Double -> Int -> IO BufferGeometry
cylinder open bottom top height sides = do
  geo <- new BufferGeometry "CylinderGeometry" (top, bottom, height, sides, 1 :: Int, open)
  call_ geo "translate" (0 :: Double, height / 2, 0 :: Double)
  pure geo

-- | The camera-facing glow around a crystal and on the wand's tip.
glowSprite :: Colour -> IO (Sprite, SpriteMaterial)
glowSprite colour = do
  density <- radialMask 128 [(0, 0.9), (0.3, 0.6), (1, 0)]
  mat <- grainedSprite =<< new SpriteMaterial "SpriteMaterial" =<< object ["color" := colour, "alphaMap" := density, "depthWrite" := False, "transparent" := True]
  sprite <- new Sprite "Sprite" [mat]
  pure (sprite, mat)

-- | A square texture this wide, of densities from its middle (0) to its edge (1), and
-- on to its corners.
radialMask :: Double -> [(Double, Double)] -> IO CanvasTexture
radialMask width = densityMask width width (Canvas.createRadialGradient (mid, mid, 0, mid, mid, mid))
  where
    mid = width / 2

-- | A texture of densities from its top (0) to its bottom (1).
linearMask :: [(Double, Double)] -> IO CanvasTexture
linearMask = densityMask 4 64 (Canvas.createLinearGradient (0, 0, 0, 64))

-- | A texture filled with a gradient of densities, for alpha maps.
densityMask :: Double -> Double -> Canvas.Canvas Canvas.Gradient -> [(Double, Double)] -> IO CanvasTexture
densityMask width height gradient stops = canvasTexture (round width) (round height) $ do
  g <- gradient
  forM_ stops $ \(at, density) ->
    let grey = round (255 * density) in Canvas.addColorStop (at, rgba grey grey grey 1) g
  fillGradient g
  Canvas.fillRect (0, 0, width, height)

-- | The beam: a unit open cylinder, stretched each frame.
makeBeam :: Colour -> IO Mesh
makeBeam colour = do
  geo <- new BufferGeometry "CylinderGeometry" (1 :: Double, 1 :: Double, 1 :: Double, 10 :: Int, 1 :: Int, True)
  mat <- grained =<< basicMaterial ["color" := colour, "transparent" := True, "opacity" := (0.8 :: Double), "depthWrite" := False]
  m <- newMesh geo mat
  (Three.frustumCulled .= False) m
  setVisible m False
  pure m

-- * Stars

data Stars = Stars
  { sky :: Points
  -- ^ Stays around the eye, so the stars seem endlessly far.
  , starPaint :: PointsMaterial
  }

-- | Stars the size of the noise's grains, in the same places every time.
makeStars :: Colour -> IO Stars
makeStars colour = do
  geo <- new BufferGeometry "BufferGeometry" ()
  let random seed range = randomRs range (mkStdGen seed)
      coords height angle = let across = sqrt (1 - height * height) in [across * cos angle, height, across * sin angle]
      -- Those of a group shimmer together, all over the sky.
      groups = [0 .. 7] :: [Int]
  setAttribute geo "position" 3 (concat [concat (take 40 (zipWith coords (random (2 * i + 2) (0.01, 1)) (random (2 * i + 3) (0, 2 * pi)))) | i <- groups])
  setAttribute geo "twinkle" 1 (concatMap (replicate 40 . fromIntegral) groups)
  starPaint <- new PointsMaterial "PointsMaterial" =<< object ["color" := colour, "transparent" := True, "sizeAttenuation" := False, "depthWrite" := False, "fog" := False]
  setField starPaint "defines" =<< object ["STARS" := True]
  sky <- new Points "Points" (geo, starPaint)
  -- In the fog, so what is almost lost in it doesn't hide them.
  setScale sky (V3 95 95 95)
  pure Stars{sky, starPaint}

-- | Each group of stars shimmers at its own speed. The material's opacity is the time, in
-- seconds, so that all of them are drawn at once.
starFragment :: MisoString
starFragment =
  """
  #ifdef STARS
    gl_FragColor.a = 0.55 + 0.45 * sin( opacity * ( 0.7 + 0.1 * vTwinkle ) + 2.0 * vTwinkle );
  #endif

  """

-- * Rain

-- | All raindrops, drawn at once. The GPU moves them: a drop is only sent to it when it
-- starts to fall, with where and when it will hit a surface.
data Rain = Rain
  { drops :: Mesh
  , hits :: InstancedBufferAttribute
  -- ^ Where each drop hits, and when, in seconds.
  , surfaces :: InstancedBufferAttribute
  -- ^ The way the surface faces there, and a random number from 0 to 1.
  , clock :: Uniform
  , amount :: Uniform
  -- ^ How hard it rains.
  }

-- | How many drops there are at a time, and how many start to fall in a second. Each
-- takes the place of the oldest.
dropCount, dropsPerSecond :: Int
dropCount = 3200
dropsPerSecond = 800

-- | In m/s.
dropSpeed :: Double
dropSpeed = 9

makeRain :: Colour -> IO Rain
makeRain colour = do
  geo <- new BufferGeometry "InstancedBufferGeometry" ()
  -- Triangles around a circle of radius 1, each with its number as z: the falling drop,
  -- its ripple, and the droplets that jump up.
  setAttribute geo "position" 3 (concat [[x, y, part] | part <- [0 .. 5], (x, y) <- [(-sqrt 3, -1), (sqrt 3, -1), (0, 2)]])
  let perDrop name = do
        attribute <- new InstancedBufferAttribute "InstancedBufferAttribute" . (,4 :: Int) =<< Three.floats (replicate (4 * dropCount) 0)
        call_ geo "setAttribute" (name :: MisoString, attribute)
        pure attribute
  hits <- perDrop "hit"
  surfaces <- perDrop "surface"
  let uniform = fmap Uniform . toJSVal =<< object ["value" := (0 :: Double)]
  clock <- uniform
  amount <- uniform
  uniforms <- object ["time" := clock, "amount" := amount]
  defines <- object ["COLOUR" := glslColour colour, "SPEED" := show dropSpeed]
  paint <- new ShaderMaterial "ShaderMaterial" =<< object ["uniforms" := uniforms, "defines" := defines, "vertexShader" := rainVertex, "fragmentShader" := rainFragment, "transparent" := True, "depthWrite" := False, "side" := doubleSide]
  drops <- newMesh geo paint
  (Three.frustumCulled .= False) drops
  setField drops "renderOrder" (1 :: Int) -- Over the checkpoints' circles.
  pure Rain{drops, hits, surfaces, clock, amount}

rainVertex :: MisoString
rainVertex =
  """
  uniform float time;
  uniform float amount;
  attribute vec4 hit;
  attribute vec4 surface;
  varying vec2 vAt;
  varying float vDensity;
  flat varying int vPart;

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
    vec3 at;

    if ( vPart == 0 ) {
      // It goes into the surface from its lower end on.
      float bottom = max( height, 0.0 );
      float top = height + 0.65;
      vDensity = top > 0.0 ? 0.7 : 0.0;
      at = hit.xyz + vec3( 0.0, position.y < 0.0 ? bottom : top, 0.0 );
      float width = max( 0.008, pixel );
      vDensity *= 0.008 / width;
      at += position.x * width * normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) );
    } else if ( vPart == 1 ) {
      float age = since / 0.9;
      vDensity = age > 0.0 && age < 1.0 ? 0.9 * ( 1.0 - age ) * ( 1.0 - age ) : 0.0;
      float radius = ( 0.14 + 0.16 * surface.w ) * sqrt( max( age, 0.0 ) );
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
      vec3 right = normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) );
      at += size * ( position.x * right + position.y * normalize( cross( toEye, right ) ) );
    }

    // From a light rain, with a sixth of the drops, to all of them.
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

  // A ring this wide, blurred to at least a pixel.
  float ring( float from, float radius ) {
    float width = max( 0.1, fwidth( from ) );
    return 0.1 / width * max( 1.0 - abs( from - radius ) / width, 0.0 );
  }

  void main() {
    float from = length( vAt );
    float share = vPart == 0 ? max( 0.5 - 0.5 * vAt.y, 0.0 ) * max( 1.0 - vAt.x * vAt.x, 0.0 )
      : vPart == 1 ? ring( from, 0.88 ) + 0.5 * ring( from, 0.5 )
      : 1.0 - smoothstep( 0.5, 1.0, from );
    gl_FragColor = vec4( COLOUR, share * vDensity );
  }
  """

-- | Sends the drops to the GPU that started to fall since the last frame. All of them, as
-- if it had rained all along, when the last frame was somewhere else or without rain.
drawRain :: Rain -> Frame -> Motion -> Motion -> IO ()
drawRain r f was now = do
  setVisible r.drops (isJust f.rain)
  forM_ f.rain $ \amount -> do
    (Three.value .= amount) r.amount
    (Three.value .= now.time) r.clock
    forM_ [max (lastDrop + 1) (newest - dropCount + 1) .. newest] $ \i -> do
      let (at, time, facing, random) = raindrop f.eye.y centre below i
          place = i `mod` dropCount
      Three.setVertex r.hits place at time
      Three.setVertex r.surfaces place facing random
  where
    moved = f.eye - was.lastEye
    elsewhere = not was.raining || was.inLevel /= now.inLevel || norm moved > 3
    dropsAt time = floor (time * fromIntegral dropsPerSecond) :: Int
    newest = dropsAt now.time
    lastDrop = if elsewhere then newest - dropCount else dropsAt was.time
    -- It takes about a second to come down to the player, who will be further by then.
    centre = if elsewhere then f.eye else f.eye + horizontal (speedOf (now.time - was.time) was.lastEye f.eye)
    below = [p | s <- f.level.solids, let p = s.poly, all (\axis -> axis p.polyMin < axis centre + rainReach && axis p.polyMax > axis centre - rainReach) [(.x), (.z)]]

-- | How far from the player it rains, in metres.
rainReach :: Double
rainReach = 26

-- | Where and when a drop hits, the way the surface faces there, and a random number. It
-- falls onto the highest surface, so it is dry under a roof. Takes the height of the eye,
-- the middle of the rain, and what may be hit.
raindrop :: Double -> Vec -> [Poly] -> Int -> (Vec, Double, Vec, Double)
raindrop eyeHeight centre below i = (V3 x ground z, started + (max ground eyeHeight + 10 - ground) / dropSpeed, facing, w)
  where
    (u, g1) = uniformR (0, 1) (mkStdGen i)
    (v, g2) = uniformR (0, 2 * pi) g1
    (w, _) = uniformR (0, 1) g2
    -- Denser close to the player.
    away = rainReach * u ** 0.7 :: Double
    V3 x _ z = centre + away *^ V3 (cos v) 0 (sin v)
    started = fromIntegral i / fromIntegral dropsPerSecond
    (ground, facing) = foldl' higher (eyeHeight - 40, up) (mapMaybe (topAt x z) below)
    higher a b = if fst b > fst a then b else a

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
  }

-- | A paint to make 'dissolving' meshes with.
scatterPaint :: Colour -> [Field] -> IO MeshBasicMaterial
scatterPaint colour fields =
  -- The inside shows when the grains fly past the eye. Three.js draws it before the
  -- outside; in one pass they would cover each other in patches with the noise off.
  scattering =<< basicMaterial (["color" := colour, "transparent" := True, "side" := doubleSide] ++ fields)

-- | Makes a mesh that isn't there yet, with its own copy of a paint.
dissolving :: Double -> Double -> MeshBasicMaterial -> BufferGeometry -> IO Dissolve
dissolving spread flying like shape = do
  paint <- Three.copyOf like
  mesh <- newMesh shape paint
  setVisible mesh False
  pure Dissolve{mesh, paint, spread, flying}

-- | Shows how much of a mesh is there, if that changed since the last frame.
dissolve :: Dissolve -> Presence -> Presence -> IO ()
dissolve d was now = when (now /= was) $ do
  setVisible d.mesh (now.here > 0)
  let shown = now.density * if now.leaving then d.flying * now.here * now.here else now.here
  (Three.opacity .= shown) d.paint
  -- The second pass makes three.js look up the shader again, twice a frame. What is
  -- solid doesn't need it, nor what doesn't fly: it is flat or has no depth.
  (Three.forceSinglePass .= (shown >= 1 || d.spread == 0)) d.paint
  let scale = 1 + d.spread * (1 - now.here * now.here)
  setScale d.mesh (V3 scale scale scale)

-- | How much of a mesh is there, from 0 to 1, and its opacity when all of it is.
data Presence = Presence {here :: Double, density :: Double, leaving :: Bool}
  deriving stock (Eq)

gone :: Presence
gone = Presence 0 0 True

-- | How long it takes to come or go, in seconds.
fadeTime :: Double
fadeTime = 0.45

-- | How many times faster checkpoints dissolve and send out waves than other things.
checkpointSpeed :: Double
checkpointSpeed = 1.5

-- | Moves a presence on toward an opacity, by some seconds.
fade :: Double -> Double -> Presence -> Presence
fade dt opacity was
  | opacity <= 0 = was{here = was.here `approach` 0, leaving = True}
  | was.here <= 0 = Presence (0 `approach` 1) opacity False
  | otherwise = Presence (was.here `approach` 1) (was.density `approach` opacity) False
  where
    approach a b = a + max (-step) (min step (b - a))
    step = dt / fadeTime

-- | The colours a checkpoint can have.
checkpointRoles :: [Role]
checkpointRoles = [Green, Aqua, Gray]

-- | The opacity that each of a level's 'dissolves' should have, some seconds after its
-- checkpoint was reached.
opacities :: Frame -> Double -> [Double]
opacities f sinceReached =
  [if Set.member i f.collected then 0 else 1 | (i, _) <- zip [0 ..] f.level.orbs]
    ++ concat [checkpointOpacities f sinceReached i | (i, _) <- zip [0 ..] f.level.checkpoints]

-- | The opacities of a checkpoint's circle and wall in each of the 'checkpointRoles':
-- the next one is bright, the current one softer, and the ones behind it gray with no
-- wall.
checkpointOpacities :: Frame -> Double -> Int -> [Double]
checkpointOpacities f sinceReached i = concatMap inRole checkpointRoles
  where
    inRole role
      | role == shown = [circle, wall]
      | swapping && role == Aqua = [circle, 0]
      | otherwise = [0, 0]
    current = i == f.checkpoint
    -- While the first wave crosses it, the green stays and the aqua spreads over
    -- it. Both have the same grains, so each grain changes colour.
    swapping = current && 0.7 * waveReach * checkpointWaveAge sinceReached < 1
    (shown, circle, wall)
      | i == f.checkpoint + 1 || swapping = (Green, 0.85, 0.9)
      | current = (Aqua, 0.5, 0.55)
      | i > f.checkpoint = (Green, 0.35, 0.4)
      | otherwise = (Gray, 0.25, 0)

-- * Waves

-- | How far a checkpoint's wave runs, in the checkpoint's radii.
waveReach :: Double
waveReach = 2.2

-- | How much of a wave's time has passed after some seconds: from 0 to 1 while it runs.
waveAge :: Double -> Double
waveAge = (/ 0.7)

-- | 'waveAge' for a checkpoint's waves.
checkpointWaveAge :: Double -> Double
checkpointWaveAge = waveAge . (checkpointSpeed *)

-- | The radius (m) and age of a bhop's wave after some seconds. It bursts out and slows down.
bhopWaveAt :: Double -> (Double, Double)
bhopWaveAt since = (6 * (1 - (1 - age) ^ (2 :: Int)), age)
  where
    age = waveAge since

type Wave = (Mesh, MeshBasicMaterial)

-- | A ring of noise with a crest near its edge, that runs outward over the ground.
makeWave :: Int -> IO Wave
makeWave colour = do
  density <- radialMask 256 [(0.6, 0), (0.8, 0.2), (0.92, 1), (1, 0)]
  paint <- grained =<< basicMaterial ["color" := colour, "alphaMap" := density, "transparent" := True, "depthWrite" := False]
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
  , tipAt :: IORef Tip
  -- ^ Changes when 'wandModel' has loaded.
  }

-- | How wide the tip's glow is.
tipSize :: Double
tipSize = 0.2

-- | How much of the tip's glow gets through the wand.
tipOverShare :: Double
tipOverShare = 0.5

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
  tipAt <- newIORef Tip{point = V3 0 wandLength 0, along = up}
  let wand = Wand{group, wiggle, tip, tipMaterial, tipOverMaterial, tipAt}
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
  top <- case [o | (o, name) <- zip parts names, "tip" `isPrefixOf` map toLower (fromMisoString name)] of
    marker : _ -> do
      p <- call (marker ! "position") "clone" ()
      vec3 =<< call marker "getWorldPosition" [p]
    [] -> do
      box <- new id "Box3" ()
      call_ box "setFromObject" [model]
      V3 lx _ lz <- vec3 =<< box ! "min"
      V3 hx hy hz <- vec3 =<< box ! "max"
      pure (V3 ((lx + hx) / 2) hy ((lz + hz) / 2))
  end <- concatMap (filter (\p -> norm (p - top) < norm top / 5)) <$> mapM vertices parts
  let len = norm top
      -- From the middle of the last fifth of the wand to its tip. Without anything
      -- there to go by, from the hand to the tip.
      along = top - sum end ^/ fromIntegral (max 1 (length end))
      scale = if len > 1e-6 then wandLength / len else 1
  scaleField <- model ! "scale"
  call_ scaleField "setScalar" [scale]
  call_ wand.wiggle "add" [model]
  add wand.wiggle wand.tip
  setPosition wand.tip (scale *^ top)
  writeIORef wand.tipAt Tip{point = scale *^ top, along = normOr up (if null end || norm along < 0.02 * len then top else along)}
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

-- * Wiggling

-- | How much is left of the wiggle of the wand and the target crystal, from 1 when
-- a GA starts to 0, and its angle now.
wiggleOf :: Frame -> (Double, Double)
wiggleOf f = (left, 0.3 * left * sin (20 * (1 - left)))
  where
    left = maybe 0 (\t -> max 0 (1 - t / 0.45)) f.sinceGa

-- | The target crystal rocks about the line to the eye (given as a direction), so it
-- looks the same from everywhere, and spins half a turn, which ends looking as it
-- began. Its centre stays put.
crystalSpin :: Frame -> Vec -> Quaternion
crystalSpin f toEye = axisAngle toEye (1.6 * angle) <> axisAngle up (pi * left ^ (3 :: Int))
  where
    (left, angle) = wiggleOf f

wandWiggle :: Frame -> Quaternion
wandWiggle f
  | isJust f.sinceGa = axisAngle (V3 0 0 1) (snd (wiggleOf f))
  | otherwise = mempty

-- * How the wand moves

-- | The wand's tip, and where the end of the wand points (it may be crooked), in the
-- wand's space.
data Tip = Tip {point :: Vec, along :: Vec}

-- | Where the wand is held, in camera space.
wandBase :: Vec
wandBase = V3 0.82 (-0.52) (-0.55)

wandLength :: Double
wandLength = 0.62

-- | The wand's rotation with no target.
wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 0.3 (-0.17) (-0.85) - wandBase))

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
onWand f hand p = f.eye + rotate f.view (wandBase + rotate hand (rotate (wandWiggle f) p))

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

resting :: Vec -> Sway
resting place = Sway place 0 0 0

-- | A leaf leans, as an acceleration from its speed and acceleration: air drags it
-- back for as long as it moves, and it swings around loosely.
leafSway :: Vec -> Vec -> Sway -> Vec
leafSway v _ s = (-150) *^ (0.045 *^ v + s.lean) - 10 *^ s.leaning

-- | The wand is heavy and held in a hand: it lags behind when the hand speeds up,
-- stops or turns, and the hand brings it back slowly.
wandSway :: Vec -> Vec -> Sway -> Vec
wandSway _ a s = (-0.3) *^ a - 60 *^ s.lean - 12 *^ s.leaning

-- | Moves it on by some seconds, to where it is now.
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
  }

-- | A leaf that points down from the origin, in two greens.
makeLeaf :: Colour -> IO Leaf
makeLeaf green = do
  blade <- new Group "Group" ()
  setField blade "renderOrder" (2 :: Int) -- Over the waves.
  growth <- linearMask [(0.4, 0), (0.6, 1)]
  -- 'polygons' has 10 m to a texture unit. The leaf is as long as 0.4 of the texture.
  setRepeat growth 0 (-(4 / leafLength))
  halves <- forM [(1, green), (-1, blend 0.2 green 0)] $ \(side, colour) -> do
    paint <- grained =<< basicMaterial ["color" := colour, "alphaMap" := growth, "transparent" := True, "depthWrite" := False, "side" := doubleSide, "forceSinglePass" := True]
    let edge = [(0, 0), (0.17, 0.18), (0.25, 0.4), (0.18, 0.7), (0, 1)]
    half <- polygons [[leafLength *^ V3 (side * x) (-y) (0.3 * x) | (x, y) <- edge]]
    add blade =<< newMesh half paint
    pure paint
  pure Leaf{blade, halves, growth}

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

-- | On top of the stick of 'wandModel', just below its fork, in the wand's space.
leafRoot :: Vec
leafRoot = V3 0 0.275 (-0.05)

leafLength :: Double
leafLength = 0.15

-- | How long the leaf takes to grow, and to fall, in seconds.
growTime, fallTime :: Double
growTime = 0.35
fallTime = 0.8

-- | Moves the leaf on by some seconds: whether it is on the wand, the eye in the last
-- frame and now, and where its root is on the wand.
moveLeaf :: Double -> Bool -> Vec -> Vec -> Vec -> LeafState -> LeafState
moveLeaf dt held eyeWas eye root was
  | held && was.fallen > 0 = LeafState{bend = resting root, from = root - eye, falling = 0, grown = 0, fallen = 0}
  | held = was{bend = swaying leafSway dt root was.bend, from = root - eye, grown = min 1 (was.grown + step / growTime)}
  | otherwise = was{falling, from = was.from + step *^ falling, fallen = min 1 (was.fallen + step / fallTime)}
  where
    step = min 0.05 dt
    -- Mostly carried along with the player, or it would be gone at once.
    falling = was.falling + step *^ (V3 0 (-3) 0 - 0.25 *^ speedOf dt eyeWas eye - 2 *^ was.falling)

-- | The leaf's rotation in the world. It turns over as it falls.
leafTurn :: Frame -> LeafState -> Quaternion
leafTurn f l = leant (rotate still (V3 0 (-1) 0)) l.bend <> still <> flutter
  where
    still = f.view <> strike f <> axisAngle (V3 0 0 1) (pi + 0.1)
    flutter = axisAngle (V3 0 0 1) (2 * l.fallen + 0.6 * sin (8 * l.fallen))

vec3 :: JSVal -> IO Vec
vec3 v = V3 <$> get v "x" <*> get v "y" <*> get v "z"

-- * What moves

-- | Everything that moves, at the time of a frame.
data Motion = Motion
  { time :: Double
  -- ^ In seconds.
  , inLevel :: Maybe Int
  -- ^ The number of the level that the lists are for.
  , dissolvesHere :: [Presence]
  , crystalsHere :: [Presence]
  , settled :: Maybe (Int, Set Int, [Vec])
  -- ^ Those lists don't change while the checkpoint, the orbs picked up and the active
  -- crystals are these. Nothing while something still comes or goes.
  , reached :: (Int, Double)
  -- ^ The checkpoint the player is at, and when they reached it.
  , lastEye :: Vec
  , raining :: Bool
  , glow :: Double
  -- ^ Of the wand's tip, from 0 to 1.
  , aim :: Quaternion
  -- ^ The wand's rotation toward the target.
  , swayNow :: Sway
  -- ^ Of the whole wand, in the world.
  , hand :: Quaternion
  -- ^ The wand's rotation with all but its wiggle, seen from the camera.
  , leafNow :: LeafState
  }

-- | Before the first frame, at a time.
motionless :: Double -> Motion
motionless time =
  Motion
    { time
    , inLevel = Nothing
    , dissolvesHere = []
    , crystalsHere = []
    , settled = Nothing
    , reached = (0, 0)
    , lastEye = 0
    , raining = False
    , glow = 0
    , aim = wandRest
    , swayNow = resting 0
    , hand = wandRest
    , leafNow = LeafState{bend = resting 0, from = 0, falling = 0, grown = 0, fallen = 1}
    }

-- | In a new level, and in what was added to it, everything still has to come.
enter :: Frame -> Motion -> Motion
enter f m
  | m.inLevel /= Just f.levelNumber = enter f m{inLevel = Just f.levelNumber, dissolvesHere = [], crystalsHere = [], settled = Nothing, reached = (maxBound, 0)}
  | length m.dissolvesHere == length (opacities f 0) && length m.crystalsHere == length f.level.crystals = m
  | otherwise = m{dissolvesHere = filled (opacities f 0) m.dissolvesHere, crystalsHere = filled f.level.crystals m.crystalsHere, settled = Nothing}
  where
    filled things here = here ++ map (const gone) (drop (length here) things)

-- | Moves everything on to a time.
advance :: Tip -> Double -> Frame -> Motion -> Motion
advance tip now f was =
  Motion
    { time = now
    , inLevel = was.inLevel
    , dissolvesHere
    , crystalsHere
    , settled = if was.settled == asked || swapped && dissolvesHere == was.dissolvesHere && crystalsHere == was.crystalsHere then asked else Nothing
    , reached
    , lastEye = f.eye
    , raining = isJust f.rain
    , -- A quarter of the way in every frame.
      glow = was.glow + 0.25 * ((if f.gaReady then 1 else 0) - was.glow)
    , aim
    , swayNow
    , hand
    , leafNow = moveLeaf dt f.bhopStored was.lastEye f.eye (onWand f hand leafRoot) was.leafNow
    }
  where
    dt = now - was.time
    asked = Just (f.checkpoint, f.collected, f.crystals)
    (dissolvesHere, crystalsHere)
      | was.settled == asked = (was.dissolvesHere, was.crystalsHere)
      | otherwise =
          ( forced (zipWith3 (\speed -> fade (speed * dt)) dissolveSpeeds (opacities f sinceReached) was.dissolvesHere)
          , -- 30% faster than the other dissolves.
            forced (zipWith (\c -> fade (1.3 * dt) (if c.crystalPos `elem` f.crystals then 1 else 0)) f.level.crystals was.crystalsHere)
          )
    -- Long after the waves of 'checkpointOpacities'.
    swapped = sinceReached > 2
    -- In the order of 'opacities'.
    dissolveSpeeds = map (const 1) f.level.orbs ++ repeat checkpointSpeed
    -- Lists are lazy: what a frame leaves uncomputed would keep the frame before it, and
    -- so all of them, in memory.
    forced xs = foldr seq xs xs
    -- A reached checkpoint sends out waves; going back to an earlier one doesn't.
    reached = case compare f.checkpoint (fst was.reached) of
      GT -> (f.checkpoint, now)
      LT -> (f.checkpoint, -1000)
      EQ -> was.reached
    sinceReached = now - snd reached
    -- The tip points at the crystal, not the whole wand, which is crooked.
    aimed = maybe wandRest (\b -> aiming tip.point tip.along wandRest (rotate (conjugate f.view) (b - f.eye) - wandBase)) f.target
    aim = between was.aim aimed 0.25
    steady = strike f <> aim
    along = rotate (f.view <> steady) up
    swayNow = swaying wandSway dt (f.eye + rotate f.view wandBase + wandLength *^ along) was.swayNow
    hand = conjugate f.view <> leant along swayNow <> f.view <> steady

-- * Drawing

-- | The time since the page loaded.
seconds :: IO Double
seconds = (/ 1000) <$> performanceNow

draw :: Scene3D -> Frame -> IO ()
draw s f = do
  old <- readIORef s.drawn
  size <- windowSize
  when (old.size /= size) $ resize s size
  lv <- levelFor s f old.levelView
  let noisyWas = if Just f.levelNumber == ((.shown) <$> old.levelView) then old.noisy else Nothing
  when (noisyWas /= Just f.noise) $ Three.setGrain f.noise s.scene

  tip <- readIORef s.wand.tipAt
  time <- seconds
  let was = enter f old.motion
      now = advance tip time f was
  writeIORef s.drawn Drawn{size, levelView = Just lv, noisy = Just f.noise, motion = now}

  setPosition s.camera f.eye
  setQuaternion s.camera f.view
  setPosition s.stars.sky f.eye
  (Three.opacity .= time) s.stars.starPaint
  unless (isJust was.settled && was.settled == now.settled) $ sequence_ (zipWith3 dissolve lv.dissolves was.dissolvesHere now.dissolvesHere)
  drawRain s.shower f old.motion now
  drawCheckpoint s f was now
  drawCrystals lv f was now
  case f.bhop of
    -- It keeps up with the player, who would outrun it.
    Just (ground, since) | since < 2 -> uncurry (runWave s.bhopWave (withY ground f.eye)) (bhopWaveAt since)
    -- A reset can end it early.
    _other -> setVisible (fst s.bhopWave) False
  drawWand s.wand f now
  drawLeaf s.leaf f now.leafNow
  drawBeam s.beam (onWand f now.hand tip.point) f.beamed
  Three.render s.renderer s.scene s.camera

resize :: Scene3D -> (Int, Int) -> IO ()
resize s (w, h) = do
  Three.setSize s.renderer w h
  setField s.camera "aspect" (fromIntegral w / fromIntegral h :: Double)
  call_ s.camera "updateProjectionMatrix" ()
  setField s.stars.starPaint "size" (fromIntegral h / 500 :: Double)

-- | The waves that a reached checkpoint sends out.
drawCheckpoint :: Scene3D -> Frame -> Motion -> Motion -> IO ()
drawCheckpoint s f was now =
  -- Also in the first frame after the waves, which hides them.
  when (now.reached /= was.reached || checkpointWaveAge (was.time - snd now.reached) < 2) $
    forM_ (take 1 (drop f.checkpoint f.level.checkpoints)) $ \c -> do
      let age = checkpointWaveAge (now.time - snd now.reached)
          -- 'polygons' has 10 m to a texture unit.
          k = 5 / (c.cpRadius * waveReach * max 0.001 age)
      setRepeat (s.paints.aquaMask f.checkpoint) k k
      forM_ (zip [0, 0.3] s.checkpointWaves) $ \(behind, wave) ->
        runWave wave c.cpCentre (c.cpRadius * waveReach * (age - behind)) (age - behind)

drawCrystals :: LevelView -> Frame -> Motion -> Motion -> IO ()
drawCrystals lv f was now =
  -- What stays gray doesn't change.
  forM_ (filter (\(_, before, after) -> before.here > 0 || after.here > 0) (zip3 lv.crystalViews was.crystalsHere now.crystalsHere)) $ \(c, before, after) -> do
    let targeted = f.target == Just c.at && c.at `elem` f.crystals
        toEye = normOr up (f.eye - c.at)
    dissolve c.active before after
    setVisible c.inactive (after.here < 1)
    setVisible c.halo targeted
    -- The outline of an ellipsoid: tall from the side, round from above and below.
    setScale c.halo (V3 1.9 (norm (V3 (2.5 * toEye.x) (1.9 * toEye.y) (2.5 * toEye.z))) (twinkle now.time))
    setQuaternion c.body (if targeted then crystalSpin f toEye else mempty)

drawWand :: Wand -> Frame -> Motion -> IO ()
drawWand wand f now = do
  setQuaternion wand.group now.hand
  setQuaternion wand.wiggle (wandWiggle f)
  (Three.opacity .= now.glow) wand.tipMaterial
  (Three.opacity .= now.glow * tipOverShare) wand.tipOverMaterial
  setVisible wand.tip (now.glow > 0.01)
  setScale wand.tip (V3 tipSize tipSize (twinkle now.time))

drawLeaf :: Leaf -> Frame -> LeafState -> IO ()
drawLeaf leaf f now = do
  let there = now.fallen < 1
  setVisible leaf.blade there
  when there $ do
    setPosition leaf.blade (f.eye + now.from)
    setQuaternion leaf.blade (leafTurn f now)
    setOffset leaf.growth 0 (0.6 * (1 - now.grown))
    forM_ leaf.halves (Three.opacity .= 1 - now.fallen ^ (2 :: Int))

-- | The beam from the wand's tip to the beamed crystal.
drawBeam :: Mesh -> Vec -> Maybe Vec -> IO ()
drawBeam beam from to = do
  setVisible beam (isJust to)
  forM_ to $ \end -> do
    let d = end - from
        len = norm d
    setPosition beam (from + 0.5 *^ d)
    setScale beam (V3 0.035 len 0.035)
    setQuaternion beam (fromUnitVectors up (d ^/ len))
