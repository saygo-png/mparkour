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
  , checkpointMeshes :: [(Mesh, JSVal)]
  -- ^ Each checkpoint's circle, and the short fading wall standing on its edge.
  , botMeshes :: [(Mesh, JSVal)]
  -- ^ Each bot's crystal, and the soft glow shown around it when it is the target.
  , wand :: JSVal
  -- ^ The wand in the player's hand: @{group, tip, wiggle}@, a child of the camera.
  , beam :: JSVal
  -- ^ The beam from the wand's tip to the beamed bot: a stretched cylinder.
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
  , sinceGa :: Maybe Double
  -- ^ Seconds since the current GA started: the wand wiggles.
  , gaReady :: Bool
  -- ^ GA is off cooldown and has a use left: the wand's tip glows.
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
  -- One mesh per bot (built around its centre, so it can wiggle in place),
  -- and a soft glow around it for when it is the target.
  let crystal = polyFaces (shapePoly (botShape (Bot 0)))
  botMeshes <- forM level.bots $ \b -> do
    mat <- basic yellow 1
    m <- polygonMesh crystal mat
    setPosition m b.botPos
    glow <- glowSprite
    setVisible glow False
    void $ m # ("add" :: MisoString) $ [glow]
    add scene m
    pure (m, glow)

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
    wall <- fadingWall c.cpRadius
    setPosition wall c.cpCentre
    add scene wall
    pure (m, wall)

  -- The wand is a child of the camera, so the camera joins the scene.
  add scene camera
  wand <- makeWand
  void $ camera # ("add" :: MisoString) $ [wand ! ("group" :: MisoString)]
  beam <-
    [js|
      const m = new THREE.Mesh(
        new THREE.CylinderGeometry(1, 1, 1, 10, 1, true),
        new THREE.MeshBasicMaterial({ color: 0xfabd2f, transparent: true, opacity: 0.8, depthWrite: false }));
      m.frustumCulled = false;
      m.visible = false;
      return m;
    |]
  add scene beam

  size <- newIORef (0, 0)
  pure Scene3D{renderer, scene, camera, orbMeshes, checkpointMeshes, botMeshes, wand, beam, bots = map (.botPos) level.bots, size}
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
  -- Old ones are ground now: gray, with no wall.
  forM_ (zip [0 ..] s.checkpointMeshes) $ \(i, (m, wall)) -> do
    let (hex, opacity, wallOpacity) =
          if
            | i == f.checkpoint + 1 -> (green, 0.85 :: Double, 0.9 :: Double)
            | i == f.checkpoint -> (aqua, 0.5, 0.55)
            | i > f.checkpoint -> (green, 0.35, 0.4)
            | otherwise -> (gray, 0.25, 0)
    forM_ [(toJSVal m, opacity), (toJSVal wall, wallOpacity)] $ \(obj, o) -> do
      mat <- obj >>= (! ("material" :: MisoString))
      c <- mat ! ("color" :: MisoString)
      void $ c # ("setHex" :: MisoString) $ [hex]
      setField mat "opacity" o
    setVisible wall (wallOpacity > 0)

  -- The wand wiggles for a moment when a GA starts, and the target's crystal
  -- wiggles with it, in step, as if the wand moved it.
  let wiggle = case f.sinceGa of
        Just t | t < 0.45 -> sin (t * 45) * 0.3 * (1 - t / 0.45)
        _ -> 0
  wandWiggle <- s.wand ! ("wiggle" :: MisoString)
  wandRot <- wandWiggle ! ("rotation" :: MisoString)
  setField wandRot "z" wiggle
  glowTip s.wand f.gaReady
  -- A faint glow appears around the target, and the wand turns to point at it.
  forM_ (zip [0 ..] s.botMeshes) $ \(i, (m, glow)) -> do
    let targeted = f.target == Just i
    setVisible glow targeted
    rot <- m ! ("rotation" :: MisoString)
    setField rot "z" (if targeted then wiggle * 1.6 else 0)
  aimWand s.camera s.wand ((s.bots !!) <$> f.target)
  case f.beamed of
    Just i -> stretchBeam s.camera s.wand s.beam (s.bots !! i)
    Nothing -> setVisible s.beam False

  WebGLRenderer.render (s.scene, s.camera) s.renderer

{- | A branchy stick with a glowing tip, coming in from the bottom-right
corner of the view. Returns @{group, tip, wiggle, base, rest}@: @wiggle@ is the part that
shakes when a GA starts.
-}
makeWand :: IO JSVal
makeWand =
  [js|
    const wood = new THREE.MeshLambertMaterial({ color: 0x8f6a46, flatShading: true });
    const group = new THREE.Group();
    const stick = (r0, r1, len) => {
      const g = new THREE.CylinderGeometry(r1, r0, len, 6);
      g.translate(0, len / 2, 0);
      return new THREE.Mesh(g, wood);
    };
    const wiggle = new THREE.Group();
    group.add(wiggle);
    const main = stick(0.02, 0.009, 0.62);
    wiggle.add(main);
    [[0.3, 0.7, 0.12], [0.42, -0.8, 0.1], [0.5, 0.5, 0.07]].forEach(([y, a, len]) => {
      const t = stick(0.007, 0.003, len);
      t.position.y = y;
      t.rotation.z = a;
      t.rotation.y = y * 9;
      main.add(t);
    });
    /* The tip: a soft yellow glow, shown while GA is ready. The beam starts here. */
    const c = document.createElement("canvas");
    c.width = c.height = 64;
    const g = c.getContext("2d");
    const grad = g.createRadialGradient(32, 32, 0, 32, 32, 32);
    grad.addColorStop(0, "rgba(255, 236, 170, 1)");
    grad.addColorStop(0.2, "rgba(250, 189, 47, 0.8)");
    grad.addColorStop(0.5, "rgba(250, 189, 47, 0.25)");
    grad.addColorStop(1, "rgba(250, 189, 47, 0)");
    g.fillStyle = grad;
    g.fillRect(0, 0, 64, 64);
    const tex = new THREE.CanvasTexture(c);
    tex.colorSpace = THREE.SRGBColorSpace;
    const tip = new THREE.Sprite(new THREE.SpriteMaterial({
      map: tex, blending: THREE.AdditiveBlending, depthWrite: false, transparent: true, opacity: 0 }));
    tip.scale.set(0.11, 0.11, 1);
    tip.position.y = 0.62;
    main.add(tip);
    /* From just past the bottom-right corner of the view, reaching in toward the middle. */
    const base = new THREE.Vector3(0.82, -0.52, -0.55);
    const toward = new THREE.Vector3(0.3, -0.17, -0.85);
    group.position.copy(base);
    group.quaternion.setFromUnitVectors(new THREE.Vector3(0, 1, 0), toward.sub(base).normalize());
    return { group, tip, wiggle, base, rest: group.quaternion.clone() };
  |]

-- | Fades the wand's tip glow in while GA is ready, and out while it isn't.
glowTip :: JSVal -> Bool -> IO ()
glowTip wand ready =
  [js|
    const m = ${wand}.tip.material;
    m.opacity += ((${ready} ? 1 : 0) - m.opacity) * 0.25;
    ${wand}.tip.visible = m.opacity > 0.01;
  |]

-- | Points the beam from the wand's tip to the bot.
stretchBeam :: PerspectiveCamera -> JSVal -> JSVal -> V3 -> IO ()
stretchBeam camera wand beam (Vector3 x y z) =
  [js|
    ${camera}.updateMatrixWorld(true);
    const from = ${wand}.tip.getWorldPosition(new THREE.Vector3());
    const to = new THREE.Vector3(${x}, ${y}, ${z});
    const d = to.clone().sub(from);
    const len = d.length();
    ${beam}.position.copy(from).addScaledVector(d, 0.5);
    ${beam}.scale.set(0.035, len, 0.035);
    ${beam}.quaternion.setFromUnitVectors(new THREE.Vector3(0, 1, 0), d.divideScalar(len));
    ${beam}.visible = true;
  |]

{- | The wall of an open cylinder standing on a checkpoint's circle: the
circle's colour at the bottom, fading upward to 10%. Short, so it just marks the
circle when the ground is seen at a low angle.
-}
fadingWall :: Double -> IO JSVal
fadingWall radius =
  [js|
    const c = document.createElement("canvas");
    c.width = 4; c.height = 64;
    const g = c.getContext("2d");
    const grad = g.createLinearGradient(0, 0, 0, 64);
    grad.addColorStop(0, "#1a1a1a");
    grad.addColorStop(1, "#fff");
    g.fillStyle = grad;
    g.fillRect(0, 0, 4, 64);
    const fade = new THREE.CanvasTexture(c);
    const geo = new THREE.CylinderGeometry(${radius}, ${radius}, 0.49, 64, 1, true);
    geo.translate(0, 0.245, 0);
    const mat = new THREE.MeshBasicMaterial({
      color: 0xb8bb26, alphaMap: fade, transparent: true, depthWrite: false, side: THREE.DoubleSide });
    return new THREE.Mesh(geo, mat);
  |]

{- | Turns the wand toward the target (smoothly, over a few frames), or back
to its resting angle when there is none.
-}
aimWand :: PerspectiveCamera -> JSVal -> Maybe V3 -> IO ()
aimWand camera wand target = do
  let (has, Vector3 x y z) = maybe (False, 0) (True,) target
  [js|
    const w = ${wand};
    let goal = w.rest;
    if (${has}) {
      ${camera}.updateMatrixWorld(true);
      const local = ${camera}.worldToLocal(new THREE.Vector3(${x}, ${y}, ${z}));
      const dir = local.sub(w.base).normalize();
      goal = new THREE.Quaternion().setFromUnitVectors(new THREE.Vector3(0, 1, 0), dir);
    }
    w.group.quaternion.slerp(goal, 0.25);
  |]

{- | A faint yellow halo: a camera-facing sprite with a radial gradient,
stretched vertically to match the diamond. It
depth-tests against the crystal, so it only shows around it.
-}
glowSprite :: IO JSVal
glowSprite =
  [js|
    const c = document.createElement("canvas");
    c.width = c.height = 128;
    const g = c.getContext("2d");
    const grad = g.createRadialGradient(64, 64, 0, 64, 64, 64);
    grad.addColorStop(0, "rgba(250, 189, 47, 0.4)");
    grad.addColorStop(0.3, "rgba(250, 189, 47, 0.22)");
    grad.addColorStop(1, "rgba(250, 189, 47, 0)");
    g.fillStyle = grad;
    g.fillRect(0, 0, 128, 128);
    const tex = new THREE.CanvasTexture(c);
    tex.colorSpace = THREE.SRGBColorSpace;
    const sprite = new THREE.Sprite(new THREE.SpriteMaterial({
      map: tex, blending: THREE.AdditiveBlending, depthWrite: false, transparent: true }));
    sprite.scale.set(1.9, 2.5, 1);
    return sprite;
  |]
