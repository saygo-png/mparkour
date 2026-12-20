{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

{- | Draws the level with three.js (through the three.hs bindings and miso's JS
DSL). Every solid is drawn from the same polygons the physics collides with
('polyFaces'), so what you see is what you hit.

Draw calls stay low: one merged mesh per solid material, one for all the
bots, two grids on the ground, and one small mesh per orb, checkpoint and
marker.

The palette is gruvbox dark.
-}
module Render (
  Scene3D,
  Frame (..),
  setup,
  draw,
) where

import Control.Monad (forM, forM_, void, when)
import Data.IORef
import Data.Set (Set)
import Data.Set qualified as Set
import Miso.DSL hiding ((!!))
import Miso.FFI.QQ (js)
import Miso.String (MisoString)
import Mparkour.Geometry
import Mparkour.Level
import THREE.Internal qualified as THREE
import THREE.Mesh (Mesh (..))
import THREE.MeshBasicMaterial (MeshBasicMaterial (..))
import THREE.MeshLambertMaterial (MeshLambertMaterial (..))
import THREE.PerspectiveCamera (PerspectiveCamera (..))
import THREE.PerspectiveCamera qualified as PerspectiveCamera
import THREE.Scene (Scene (..))
import THREE.Scene qualified as Scene
import THREE.WebGLRenderer (WebGLRenderer (..))
import THREE.WebGLRenderer qualified as WebGLRenderer

data Scene3D = Scene3D
  { renderer :: WebGLRenderer
  , scene :: Scene
  , camera :: PerspectiveCamera
  , orbMeshes :: [Mesh]
  , checkpointMeshes :: [Mesh]
  , targetMarker :: Mesh
  , beamLine :: JSVal
  , bots :: [V3]
  , size :: IORef (Double, Double)
  }

-- | What one frame shows.
data Frame = Frame
  { eye :: V3
  , yaw :: Double
  , pitch :: Double
  , target :: Maybe Int
  -- ^ The bot GA would fly to.
  , beamed :: Maybe Int
  , checkpoint :: Int
  -- ^ The last checkpoint reached.
  , collected :: Set Int
  }

-- | Sets up the renderer on the canvas and builds the level's meshes.
setup :: Level -> JSVal -> IO Scene3D
setup level canvas = do
  -- The context is made here so it can ask for a fast GPU and a low-latency
  -- (desynchronized) canvas.
  ctxOpts <- createWith [("antialias" :: MisoString, True), ("desynchronized", True)]
  setField ctxOpts "powerPreference" ("high-performance" :: MisoString)
  ctx <- canvas # ("getContext" :: MisoString) $ ("webgl2" :: MisoString, ctxOpts)
  rendererOpts <- create
  setField rendererOpts "canvas" canvas
  setField rendererOpts "context" ctx
  renderer <- THREE.new WebGLRenderer "WebGLRenderer" rendererOpts
  dpr <- fromJSValUnchecked =<< jsg "window" ! "devicePixelRatio"
  void $ renderer # ("setPixelRatio" :: MisoString) $ [min 1.5 (dpr :: Double)]

  scene <- Scene.new
  setField scene "background" =<< color bg
  fog <- THREE.new id "Fog" (bg, 70 :: Double, 280 :: Double)
  setField scene "fog" fog
  hemi <- THREE.new id "HemisphereLight" (0xfbf1c7 :: Int, bg, 2.0 :: Double)
  sun <- THREE.new id "DirectionalLight" (0xfbf1c7 :: Int, 1.4 :: Double)
  sunPos <- sun ! "position"
  void $ sunPos # ("set" :: MisoString) $ (0.4 :: Double, 1 :: Double, 0.25 :: Double)
  mapM_ (add scene) [hemi, sun]

  camera <- PerspectiveCamera.new (80, 16 / 9, 0.05, 1000)
  camRot <- camera ! "rotation"
  setField camRot "order" ("YXZ" :: MisoString)

  -- The level: one merged mesh per material, built from the collision polygons.
  forM_ [minBound .. maxBound] $ \m -> do
    let faces = concat [polyFaces s.poly | s <- level.solids, s.material == m]
    when (not (null faces)) $ do
      mat <- solidMaterial m
      add scene =<< polygonMesh faces mat
  forM_ level.killZones $ \k -> do
    mat <- basic red 0.35
    add scene =<< polygonMesh (polyFaces k.poly) mat
  -- The bots: not solid, drawn from the same diamond the targeting aims at.
  botMat <- basic yellow 1
  add scene =<< polygonMesh (concat [polyFaces (shapePoly (botShape b)) | b <- level.bots]) botMat

  orbMeshes <- forM level.orbs $ \o -> do
    mat <- basic (case o.orbKind of Refresh -> blue; RequiredFor _ -> purple) 0.9
    m <- sphere o.orbCentre o.orbRadius mat
    add scene m
    pure m
  -- Checkpoints: flat circles on the ground, the same circle the feet must land in.
  checkpointMeshes <- forM level.checkpoints $ \c -> do
    mat <- basic green 0.8
    setField mat "depthWrite" False
    geo <- THREE.new id "CircleGeometry" (c.cpRadius, 48 :: Int)
    m <- THREE.new Mesh "Mesh" (geo, mat)
    setPosition m (c.cpCentre + v3 0 0.03 0)
    rot <- m ! "rotation"
    setField rot "x" (-(pi / 2) :: Double)
    add scene m
    pure m

  markerMat <- basic orange 0.9
  setField markerMat "wireframe" True
  markerGeo <- THREE.new id "IcosahedronGeometry" (1.1 :: Double, 1 :: Int)
  targetMarker <- THREE.new Mesh "Mesh" (markerGeo, markerMat)
  add scene targetMarker

  lineGeo <- THREE.new id "BufferGeometry" ()
  linePositions <- float32Attribute 3 (replicate 6 0)
  void $ lineGeo # ("setAttribute" :: MisoString) $ ("position" :: MisoString, linePositions)
  lineMat <- THREE.new id "LineBasicMaterial" =<< createWith [("color" :: MisoString, yellow)]
  beamLine <- THREE.new id "Line" (lineGeo, lineMat)
  setField beamLine "frustumCulled" False
  add scene beamLine

  size <- newIORef (0, 0)
  pure Scene3D{renderer, scene, camera, orbMeshes, checkpointMeshes, targetMarker, beamLine, bots = map (.botPos) level.bots, size}
  where
    add :: (ToObject parent, ToJSVal child) => parent -> child -> IO ()
    add parent child = do
      c <- toJSVal child
      void $ parent # ("add" :: MisoString) $ [c]

-- * Gruvbox dark

bg, red, green, yellow, blue, purple, aqua, orange, gray :: Int
bg = 0x282828
red = 0xfb4934
green = 0xb8bb26
yellow = 0xfabd2f
blue = 0x83a598
purple = 0xd3869b
aqua = 0x8ec07c
orange = 0xfe8019
gray = 0x928374

color :: Int -> IO JSVal
color hex = THREE.new id "Color" [hex]

basic :: Int -> Double -> IO MeshBasicMaterial
basic hex opacity = do
  opts <- createWith [("transparent" :: MisoString, opacity < 1)]
  setField opts "color" hex
  setField opts "opacity" opacity
  THREE.new MeshBasicMaterial "MeshBasicMaterial" opts

solidMaterial :: Material -> IO JSVal
solidMaterial = \case
  Stone -> lambert 0xa89984 (Nothing :: Maybe JSVal)
  Ground -> lambert 0xffffff . Just =<< gridTexture
  where
    lambert hex texture = do
      opts <- createWith [("color" :: MisoString, hex :: Int)]
      setField opts "flatShading" True
      mapM_ (setField opts "map") texture
      toJSVal =<< THREE.new MeshLambertMaterial "MeshLambertMaterial" opts

{- | The ground's pattern, to show distance: one tile is 10 m (the UVs are
world x and z over 10), with a line every 2 m and a brighter one every 10 m.
Mipmaps and anisotropy keep it from shimmering in the distance.
-}
gridTexture :: IO JSVal
gridTexture = do
  canvas :: JSVal <-
    [js|
      const c = document.createElement("canvas");
      c.width = c.height = 320;
      const g = c.getContext("2d");
      g.fillStyle = "#3c3836";
      g.fillRect(0, 0, 320, 320);
      g.fillStyle = "#504945";
      for (let i = 0; i < 5; i++) { g.fillRect(i * 64, 0, 2, 320); g.fillRect(0, i * 64, 320, 2); }
      g.fillStyle = "#7c6f64";
      g.fillRect(0, 0, 4, 320);
      g.fillRect(0, 0, 320, 4);
      return c;
    |]
  tex :: JSVal <- THREE.new id "CanvasTexture" [canvas]
  setField tex "wrapS" (1000 :: Int) -- THREE.RepeatWrapping
  setField tex "wrapT" (1000 :: Int)
  setField tex "anisotropy" (8 :: Int)
  setField tex "colorSpace" ("srgb" :: MisoString)
  pure tex

float32Attribute :: Int -> [Double] -> IO JSVal
float32Attribute itemSize xs = do
  arr <- toJSVal xs
  typed <- THREE.new id "Float32BufferAttribute" (arr, itemSize)
  pure typed

-- | A mesh of convex polygons (fanned into triangles), with flat face normals.
polygonMesh :: (ToJSVal mat) => [[V3]] -> mat -> IO Mesh
polygonMesh faces mat = do
  let tris = [(n, [a, b, c]) | face@(a : rest) <- faces, let n = faceNormal face, (b, c) <- zip rest (drop 1 rest)]
      coords (Vector3 x y z) = [x, y, z]
      positions = concat [concatMap coords vs | (_, vs) <- tris]
      normals = concat [concat (replicate 3 (coords n)) | (n, _) <- tris]
      -- Texture coordinates from the world's x and z, one unit per 10 m.
      uvs = concat [[x / 10, -(z / 10)] | (_, vs) <- tris, Vector3 x _ z <- vs]
  geo <- THREE.new id "BufferGeometry" ()
  posAttr <- float32Attribute 3 positions
  nrmAttr <- float32Attribute 3 normals
  uvAttr <- float32Attribute 2 uvs
  void $ geo # ("setAttribute" :: MisoString) $ ("position" :: MisoString, posAttr)
  void $ geo # ("setAttribute" :: MisoString) $ ("normal" :: MisoString, nrmAttr)
  void $ geo # ("setAttribute" :: MisoString) $ ("uv" :: MisoString, uvAttr)
  void $ geo # ("computeBoundingSphere" :: MisoString) $ ()
  matVal <- toJSVal mat
  THREE.new Mesh "Mesh" (geo, matVal)
  where
    faceNormal (a : b : c : _) = vnormalise (vcross (b - a) (c - a))
    faceNormal _ = up

sphere :: (ToJSVal mat) => V3 -> Double -> mat -> IO Mesh
sphere centre r mat = do
  -- Finely tessellated: these are trigger volumes, drawn as the sphere they trigger on.
  geo <- THREE.new id "SphereGeometry" (r, 32 :: Int, 20 :: Int)
  matVal <- toJSVal mat
  m <- THREE.new Mesh "Mesh" (geo, matVal)
  setPosition m centre
  pure m

setPosition :: (ToObject o) => o -> V3 -> IO ()
setPosition o (Vector3 x y z) = do
  p <- o ! "position"
  void $ p # ("set" :: MisoString) $ (x, y, z)

setVisible :: (ToObject o) => o -> Bool -> IO ()
setVisible o = setField o "visible"

draw :: Scene3D -> Frame -> IO ()
draw s f = do
  -- Follow the window size.
  w <- fromJSValUnchecked =<< jsg "window" ! "innerWidth"
  h <- fromJSValUnchecked =<< jsg "window" ! "innerHeight"
  old <- readIORef s.size
  when (old /= (w, h)) $ do
    writeIORef s.size (w, h)
    void $ s.renderer # ("setSize" :: MisoString) $ (w, h, True)
    setField s.camera "aspect" (w / h)
    void $ s.camera # ("updateProjectionMatrix" :: MisoString) $ ()

  setPosition s.camera f.eye
  rot <- s.camera ! "rotation"
  void $ rot # ("set" :: MisoString) $ (f.pitch, f.yaw, 0 :: Double)

  forM_ (zip [0 ..] s.orbMeshes) $ \(i, m) -> setVisible m (not (Set.member i f.collected))
  -- The next checkpoint is bright, the current one softer, the rest gray.
  forM_ (zip [0 ..] s.checkpointMeshes) $ \(i, m) -> do
    mat <- m ! "material"
    c <- mat ! "color"
    let (hex, opacity) =
          if
            | i == f.checkpoint + 1 -> (green, 0.85 :: Double)
            | i == f.checkpoint -> (aqua, 0.5)
            | otherwise -> (gray, 0.35)
    void $ c # ("setHex" :: MisoString) $ [hex]
    setField mat "opacity" opacity

  case f.target of
    Just i -> setVisible s.targetMarker True >> setPosition s.targetMarker (s.bots !! i)
    Nothing -> setVisible s.targetMarker False
  case f.beamed of
    Just i -> do
      setVisible s.beamLine True
      attr <- s.beamLine ! "geometry" >>= (! "attributes") >>= (! "position")
      let Vector3 x0 y0 z0 = f.eye - v3 0 0.35 0 + 0.3 *| v3 (cos f.yaw) 0 (-(sin f.yaw))
          Vector3 x1 y1 z1 = s.bots !! i
      void $ attr # ("setXYZ" :: MisoString) $ (0 :: Int, x0, y0, z0)
      void $ attr # ("setXYZ" :: MisoString) $ (1 :: Int, x1, y1, z1)
      setField attr "needsUpdate" True
    Nothing -> setVisible s.beamLine False

  WebGLRenderer.render (s.scene, s.camera) s.renderer
