{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Draws the level with three.js, from the polygons the physics collides with.
module Render (
  Scene3D,
  Frame (..),
  installShaders,
  setup,
  close,
  draw,
  picture,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, guard, mfilter, unless, when, zipWithM_)
import Data.Char (toLower)
import Data.IORef
import Data.Ix (inRange, range)
import Data.List (isPrefixOf, sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Grain (extendChunk, glslColour, grained, installGrain, shaded, twinkle)
import Miso.CSS.Color (rgba)
import Miso.Canvas qualified as Canvas
import Miso.DSL (FromJSVal (..), JSVal, ToObject, isNull, isUndefined, jsg, setField, (!))
import Miso.FFI qualified
import Miso.String (MisoString, fromMisoString)
import Mparkour.Config (fogFar)
import Mparkour.Geometry
import Mparkour.Level
import Mparkour.Math
import Mparkour.Scheme
import System.Random (mkStdGen, randomRs, uniformR)
import Three
import Web hiding (new)

data Scene3D = Scene3D
  { renderer :: JSVal
  , scene :: Object
  , camera :: Object
  , colour :: Role -> Colour
  , rainfall :: Rain
  , drawn :: IORef Drawn
  }

-- | What there is with every map. It is made for the first one, so that the page loads fast.
data Props = Props
  { paints :: Paints
  , wand :: Wand
  , beam :: Object
  , halo :: Object
  -- ^ The glow of the targeted crystal.
  , bhopWave :: Wave
  , checkpointWaves :: [Wave]
  , leaf :: Leaf
  , meadow :: Grass
  , drifting :: Object
  -- ^ Leaves and fireflies in the air.
  , sky :: Object
  -- ^ The stars. They stay around the eye, so they seem endlessly far.
  , starPaint :: Paint
  , horizon :: Object
  -- ^ Hills and a forest. They stay around the eye too, in front of the stars.
  }

-- | What the last frame drew.
data Drawn = Drawn
  { window :: (Int, Int)
  , noisy :: Maybe Bool
  , props :: Maybe Props
  -- ^ Once a map has been picked.
  , levelView :: Maybe LevelView
  , motion :: Motion
  }

data Frame = Frame
  { level :: Level
  , levelNumber :: Int
  -- ^ Changes when a new level replaces the old one, but not when solids, crystals and
  -- checkpoints are added to the ends of the level's lists.
  , picked :: Bool
  -- ^ Whether the player has picked a map. Until then, only the rain shows.
  , eye :: Vec
  , view :: Quaternion
  , crystals :: [Vec]
  -- ^ The active ones.
  , target :: Maybe Vec
  -- ^ Where GA is flying, or would.
  , beamed :: Maybe Vec
  , checkpoint :: Int
  , collected :: Set Int
  , sinceGa :: Maybe Double
  -- ^ Seconds since GA started.
  , bhop :: Maybe (Double, Double)
  -- ^ The height of the ground at the last bhop, and the seconds since.
  , bhopStored :: Bool
  , skipped :: Bool
  -- ^ The run stands still, after skipping checkpoints.
  , noise :: Bool
  , rain :: Bool
  , grass :: Bool
  , leaves :: Bool
  -- ^ And fireflies.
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

-- | Nothing without WebGL 2.
setup :: (Role -> Colour) -> JSVal -> IO (Maybe Scene3D)
setup colour canvas = do
  -- Made here to ask for a fast GPU and a desynchronized canvas.
  ctx <-
    call canvas "getContext" . ("webgl2" :: MisoString,)
      =<< object ["antialias" := True, "desynchronized" := True, "powerPreference" := ("high-performance" :: MisoString)]
  missing <- isNull ctx
  if missing then pure Nothing else Just <$> setupWith colour canvas ctx

setupWith :: (Role -> Colour) -> JSVal -> JSVal -> IO Scene3D
setupWith colour canvas ctx = do
  Obj renderer <- new "WebGLRenderer" =<< object ["canvas" := canvas, "context" := ctx]
  dpr <- get (jsg "window") "devicePixelRatio"
  call_ renderer "setPixelRatio" [min 1.5 (dpr :: Double)]

  scene <- new "Scene" ()
  setField scene "background" =<< new "Color" [colour Bg]
  setField scene "fog" =<< new "Fog" (colour Bg, fogNear, fogFar)
  camera <- new "PerspectiveCamera" (80 :: Double, 1 :: Double, 0.05 :: Double, fogFar)
  rainfall <- makeRain (colour Blue) (blend 0.5 (colour Blue) (colour Fg))
  mapM_ (add scene) [camera, rainfall.drops]
  time <- Miso.FFI.now
  drawn <- newIORef Drawn{window = (0, 0), noisy = Nothing, props = Nothing, levelView = Nothing, motion = motionless (time / 1000)}
  pure Scene3D{renderer, scene, camera, colour, rainfall, drawn}

makeProps :: Scene3D -> IO Props
makeProps Scene3D{scene, camera, colour} = do
  -- The ground of a light scheme would be brighter than white.
  let light = if colour Bg > colour Fg then 0.8 else 1 :: Double
  hemi <- new "HemisphereLight" (0xfbf1c7 :: Int, 0xa89984 :: Int, 2.6 * light)
  sun <- new "DirectionalLight" (0xfbf1c7 :: Int, 1.4 * light)
  place sun (Just still{at = V3 0.4 1 0.25})
  wand <- makeWand colour
  -- A unit open cylinder, stretched each frame.
  cylinder <- new "CylinderGeometry" (1 :: Double, 1 :: Double, 1 :: Double, 10 :: Int, 1 :: Int, True)
  beam <- newMesh cylinder =<< sheer (colour Yellow) ["opacity" := (0.8 :: Double)]
  setField beam "frustumCulled" False
  halo <- glowSprite (colour Yellow)
  bhopWave <- makeWave (colour Green)
  checkpointWaves <- mapM (makeWave . colour) [Green, Gray]
  leaf <- makeLeaf (colour Green)
  meadow <- makeGrass colour
  drifting <- makeDrifting colour meadow.wind
  (sky, starPaint) <- makeStars (colour Fg)
  horizon <- makeHorizon (colour Bg) (colour Green)
  mapM_ (add camera) [wand.held, wand.gray]
  mapM_ (add scene) ([hemi, sun, beam, halo, leaf.blade, meadow.tufts, drifting, sky, horizon] ++ map fst (bhopWave : checkpointWaves))
  paints <- makePaints colour
  pure Props{paints, wand, beam, halo, bhopWave, checkpointWaves, leaf, meadow, drifting, sky, starPaint, horizon}

-- | Frees the GPU's memory when the canvas is gone.
close :: Scene3D -> IO ()
close s = call_ s.renderer "forceContextLoss" ()

-- * Levels

-- | What the meshes of all levels share.
data Paints = Paints
  { solid :: Material -> Paint
  , killZone :: Paint
  , crystalShape :: Geometry
  , yellowCrystal :: Paint
  , grayCrystal :: Paint
  , orbPaint :: OrbKind -> Paint
  , circles :: Int -> (Texture, [Paint])
  -- ^ By the checkpoint's number, for each of the 'checkpointLooks'. The texture is a hole in
  -- the green, which is stretched to clear the circle of it. Checkpoints take turns with two, as
  -- the next one is still whole.
  , walls :: [Paint]
  -- ^ For each of the 'checkpointLooks'.
  }

data CheckpointLook
  = Reached
  | Next
  | -- | What is hidden of the next one's wall: it shows through, so that players know where to land.
    NextHidden
  | AfterNext
  deriving stock (Eq)

-- | The looks a checkpoint can have, each with its colour and more for its paints. The later
-- ones are drawn over the earlier ones.
checkpointLooks :: [(CheckpointLook, Role, [Field])]
checkpointLooks =
  [ (Reached, Gray, [])
  , (Next, Green, [])
  , -- Only where something is in front of it (GreaterDepth). It is blended, but drawn with what is
    -- solid (CustomBlending), so that the wand can be drawn over it.
    (NextHidden, Green, ["depthFunc" := (6 :: Int), "transparent" := False, "blending" := (5 :: Int)])
  , (AfterNext, Aqua, [])
  ]

makePaints :: (Role -> Colour) -> IO Paints
makePaints colour = do
  ground <- solidPaint colour Ground
  slippery <- solidPaint colour Slippery
  killZone <- basic (colour Red) ["transparent" := True, "opacity" := (0.35 :: Double)]
  crystalShape <- new "OctahedronGeometry" [1 :: Double]
  call_ crystalShape "scale" (0.45 :: Double, 0.75 :: Double, 0.45 :: Double)
  yellowCrystal <- scattering (colour Yellow) []
  grayCrystal <- scattering (colour Gray) []
  refresh <- scattering (colour Blue) []
  required <- scattering (colour Purple) []
  let circlesOf = do
        mask <- radialMask 256 [(0.7, 0), (0.95, 1)]
        circles <- forM checkpointLooks $ \(kind, role, more) ->
          scattering (colour role) (["alphaMap" := mask | kind == Next] ++ ["depthWrite" := False] ++ more)
        pure (mask, circles)
  evenCircles <- circlesOf
  oddCircles <- circlesOf
  wallFade <- linearMask [(0, 0.1), (1, 1)]
  walls <- forM checkpointLooks $ \(_, role, more) -> scattering (colour role) (["alphaMap" := wallFade, "depthWrite" := False] ++ more)
  mapM_ keep [ground, slippery, killZone]
  keep crystalShape
  pure
    Paints
      { solid = \case Ground -> ground; Slippery -> slippery
      , killZone
      , crystalShape
      , yellowCrystal
      , grayCrystal
      , orbPaint = \case Refresh -> refresh; RequiredFor _ -> required
      , circles = \number -> if even number then evenCircles else oddCircles
      , walls
      }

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
    let added :: (Level -> [a]) -> [a]
        added things = drop (length (things v.built)) (things f.level)
        extra =
          f.level
            { solids = added (.solids)
            , crystals = added (.crystals)
            , checkpoints = added (.checkpoints)
            , orbs = []
            , killZones = []
            }
    if null extra.solids && null extra.checkpoints
      then pure v
      else do
        (group, more) <- buildLevel paints (length v.built.checkpoints) extra
        add v.meshes group
        setGrain group f.noise
        pure
          v
            { built = f.level
            , dissolves = v.dissolves ++ more
            , presences = v.presences ++ map (const gone) more
            , settled = Nothing
            }
  old -> do
    (meshes, dissolves) <- buildLevel paints 0 f.level
    add scene meshes
    setGrain meshes f.noise
    -- Only now, so that three.js keeps the shaders that both use.
    forM_ old $ \o -> call_ scene "remove" [o.meshes] >> dispose o.meshes
    pure
      LevelView
        { shown = f.levelNumber
        , built = f.level
        , meshes
        , dissolves
        , presences = map (const gone) dissolves
        , settled = Nothing
        , reached = (f.checkpoint, -1000)
        }

-- | The meshes of a level, or of what was added to one after so many checkpoints, and which
-- of them come and go.
buildLevel :: Paints -> Int -> Level -> IO (Object, [Dissolve])
buildLevel paints before level = do
  group <- new "Group" ()
  let shapes paint polys = unless (null polys) $ do
        shape <- polygons (concatMap polyFaces polys)
        add group =<< newMesh shape paint
      dissolving like shape middle wanted = do
        paint <- copyOf like
        mesh <- newMesh shape paint
        place mesh Nothing
        add group mesh
        pure Dissolve{mesh, paint, middle, wanted, spread = 1.2, flying = 1, rate = 1}
      -- What is on the way to a checkpoint that is hidden is hidden too.
      onTheWay f section = section <= f.checkpoint + 1
  forM_ (range (minBound, maxBound)) $ \m -> shapes (paints.solid m) [s.poly | s <- level.solids, s.material == m]
  shapes paints.killZone (map (.poly) level.killZones)
  orbs <- forM (zip [0 ..] level.orbs) $ \(i, o) -> do
    shape <- new "SphereGeometry" (o.orbRadius, 32 :: Int, 20 :: Int)
    orb <- dissolving (paints.orbPaint o.orbKind) shape o.orbCentre $ \f _ -> if onTheWay f o.orbSection && Set.notMember i f.collected then 1 else 0
    -- The player is inside it, and has to see where to go next.
    pure orb{flying = 0.3}
  crystals <- forM level.crystals $ \c -> do
    let crystal like wanted = dissolving like paints.crystalShape c.crystalPos (\f _ -> if wanted f then 1 else 0)
    -- The yellow one covers the gray one while it is there.
    gray <- crystal paints.grayCrystal (\f -> onTheWay f c.crystalTurn.turnCheckpoint)
    yellow <- crystal paints.yellowCrystal (\f -> c.crystalPos `elem` f.crystals)
    pure [d{rate = 1.3} | d <- [gray, yellow]]
  checkpoints <- forM (zip [before ..] level.checkpoints) $ \(number, c) -> do
    let rim a = V3 (c.cpRadius * cos a) 0.03 (-(c.cpRadius * sin a))
    circle <- polygons [[rim (2 * pi * (i + 0.5) / 48) | i <- [0 .. 47]]]
    wall <- new "CylinderGeometry" (c.cpRadius, c.cpRadius, 0.49 :: Double, 64 :: Int, 1 :: Int, True)
    call_ wall "translate" (0 :: Double, 0.245 :: Double, 0 :: Double)
    forM (zip3 checkpointLooks (snd (paints.circles number)) paints.walls) $ \((kind, _, _), circlePaint, wallPaint) -> do
      let opacity = checkpointOpacity number kind
      circleParts <- dissolving circlePaint circle c.cpCentre (\f since -> fst (opacity f since))
      wallParts <- dissolving wallPaint wall c.cpCentre (\f since -> snd (opacity f since))
      forM [circleParts, wallParts] $ \d -> do
        when (kind == NextHidden) $ setField d.mesh "renderOrder" (1 :: Int) -- After what hides it.
        pure d{spread = 0, rate = checkpointSpeed}
  pure (group, orbs ++ concat crystals ++ concat (concat checkpoints))

-- | The opacity of a checkpoint's circle and wall in one of the 'checkpointLooks', some
-- seconds after the player reached the one they are at.
checkpointOpacity :: Int -> CheckpointLook -> Frame -> Double -> (Double, Double)
checkpointOpacity i kind f sinceReached
  | kind == Reached && ahead <= 0 = (0.25, if ahead == 0 && not swapping then 0.55 else 0)
  | kind == Next && (ahead == 1 || swapping) = (0.85, 0.9)
  | kind == NextHidden && ahead == 1 = (0, 0.5)
  | kind == AfterNext && ahead == 2 = (0.5, 0.55)
  | otherwise = (0, 0)
  where
    ahead = i - f.checkpoint
    -- While the first wave crosses it, it clears the green off the gray. Both have the
    -- same grains, so each grain changes colour.
    swapping = ahead == 0 && 0.7 * waveReach * waveAge (checkpointSpeed * sinceReached) < 1

-- * Dissolving

-- | A mesh that scatters into flying grains when it goes, and gathers from them when
-- it comes.
data Dissolve = Dissolve
  { mesh :: Object
  , paint :: Paint
  , middle :: Vec
  , spread :: Double
  -- ^ How far the grains fly, as a share of the mesh's size.
  , flying :: Double
  -- ^ The share of its grains that fly off when it goes.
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
    asked = Just (f.checkpoint, f.collected, f.crystals, f.target, f.sinceGa)
    -- A reached checkpoint sends out waves; going back to an earlier one doesn't.
    reached = case compare f.checkpoint (fst v.reached) of
      GT -> (f.checkpoint, time)
      LT -> (f.checkpoint, -1000)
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
        approach a b = a + max (-step) (min step (b - a))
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

basicWith :: [Field] -> Colour -> [Field] -> IO Paint
basicWith defines colour fields = grained defines =<< new "MeshBasicMaterial" =<< object ("color" := colour : fields)

basic, sheer, scattering :: Colour -> [Field] -> IO Paint
basic = basicWith []

-- | For what is see-through all over.
sheer colour fields = basic colour (["transparent" := True, "depthWrite" := False] ++ fields)

-- | For a 'Dissolve'. The inside shows when the grains fly past the eye. Three.js draws it
-- before the outside; in one pass they would cover each other in patches with the noise off.
scattering colour fields = basicWith ["GRAIN_SCATTERS" := True] colour (["transparent" := True, "side" := doubleSide] ++ fields)

-- | Each with the colours to show it in, the one it should look like, and the one
-- that sets how bright it is.
solidPaint :: (Role -> Colour) -> Material -> IO Paint
solidPaint colour = \case
  Ground ->
    lambert
      ["USE_UV" := True, "GRID_LINE" := glslColour (colour Bg1), "GRID_STRONG_LINE" := glslColour (colour Bg2)]
      (darkest : lightest : map colour [Bg, Bg1, Bg2, Bg3, Gray, Fg4, Fg])
      ground
      ground
  -- Only its own shades: the cream light would turn blue ones green.
  Slippery -> lambert [] [darkest, blend 0.25 slippery 0, slippery, blend 0.4 slippery lightest] slippery (blend (-0.4) slippery 0)
  where
    slippery = colour Slick
    ground = blend 0.5 (colour Bg) (colour Bg1)
    darkest = blend 0.25 (min (colour Bg) (colour Fg)) 0
    lightest = blend 0.5 (max (colour Bg) (colour Fg)) 0xffffff
    lambert defines palette looks paint = do
      material <- new "MeshLambertMaterial" =<< object ["color" := paint, "flatShading" := True]
      shaded ("GRAIN_RAMP" := True : defines) palette looks material

-- | The ground grid: a line every 2 m and a stronger one every 10 m.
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

setAttribute :: Geometry -> MisoString -> Int -> [Double] -> IO ()
setAttribute geo name itemSize xs = do
  attr <- new "Float32BufferAttribute" . (,itemSize) =<< floats xs
  call_ geo "setAttribute" (name, attr)

-- | Four numbers for each copy of a shape. 'setVertex' changes them.
perCopy :: Geometry -> MisoString -> [Double] -> IO JSVal
perCopy geo name numbers = do
  Obj attribute <- new "InstancedBufferAttribute" . (,4 :: Int) =<< floats numbers
  attribute <$ call_ geo "setAttribute" (name, attribute)

-- | A shape of convex polygons, with flat face normals.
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
  call_ geo "computeVertexNormals" ()
  pure geo

-- | The camera-facing glow around a crystal.
glowSprite :: Colour -> IO Object
glowSprite colour = do
  density <- radialMask 128 [(0, 0.9), (0.3, 0.6), (1, 0)]
  paint <- grained ["GRAIN_SPRITE" := True] =<< new "SpriteMaterial" =<< object ["color" := colour, "alphaMap" := density, "depthWrite" := False, "transparent" := True]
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
      coords height angle = let across = sqrt (1 - height * height) in [across * cos angle, height, across * sin angle]
      -- Those of a group shimmer together, all over the sky.
      groups = [0 .. 7] :: [Int]
      star i = take 40 (zipWith coords (random (2 * i + 2) (0.01, 1)) (random (2 * i + 3) (0, 2 * pi)))
  setAttribute geo "position" 3 (concat (concatMap star groups))
  setAttribute geo "twinkle" 1 (concatMap (replicate 40 . fromIntegral) groups)
  paint <- new "PointsMaterial" =<< object ["color" := colour, "transparent" := True, "sizeAttenuation" := False, "depthWrite" := False, "fog" := False]
  setField paint "defines" =<< object ["STARS" := True]
  points <- new "Points" (geo, paint)
  setField points "renderOrder" (-4 :: Int) -- Behind the hills.
  pure (points, paint)

-- | Each group of stars shimmers at its own speed. The material's opacity is the time.
starFragment :: MisoString
starFragment =
  """
  #ifdef STARS
    gl_FragColor.a = 0.55 + 0.45 * sin( opacity * ( 0.7 + 0.1 * vTwinkle ) + 2.0 * vTwinkle );
  #endif

  """

-- * The horizon

-- | Two rows of hills and a forest in front of them, in shades from the sky's colour to
-- another. They rise out of the mist at the height of the eye, all around it.
makeHorizon :: Colour -> Colour -> IO Object
makeHorizon sky tint = do
  group <- new "Group" ()
  -- 'polygons' has 10 m to a texture unit.
  mist <- linearMask [(0.6, 1), (1, 0)]
  forM_ (zip [-3 :: Int ..] [(0.05, slopes (hill 17 5 [3, 5, 11])), (0.1, slopes (hill 10 3 [4, 7, 13])), (0.17, slopes forestFloor ++ concat trees)]) $ \(order, (shade, faces)) -> do
    shape <- polygons faces
    row <- newMesh shape =<< sheer (blend shade sky tint) ["alphaMap" := mist, "side" := doubleSide, "forceSinglePass" := True, "fog" := False]
    setField row "renderOrder" order -- Before all else that is see-through.
    add group row
  pure group
  where
    -- Where the fog has almost swallowed the course, so that the rest of it is behind them.
    point angle height = V3 (100 * cos angle) height (100 * sin angle)
    slopes line = [[point a 0, point b 0, point b (line b), point a (line a)] | i <- [0 .. 179], let a = 2 * pi * i / 180, let b = 2 * pi * (i + 1) / 180]
    -- Whole numbers of waves around the circle, so that it closes.
    hill height swing waves angle = height + sum [swing / sqrt k * sin (k * angle + height * k) | k <- waves]
    forestFloor = hill 4 1.5 [5, 9, 16]
    trees = take 420 (zipWith3 tree (random 1 (0, 2 * pi)) (random 2 (3.5, 8)) (random 3 (0.2, 0.3)))
    random seed limits = randomRs limits (mkStdGen seed)
    -- A fir of three triangles, wide ones below.
    tree angle height slim =
      [ [point (angle - wide) (ground + low), point (angle + wide) (ground + low), point angle (ground + top)]
      | (low, top, wide) <- [(-(0.1 * height), 0.55 * height, width), (0.25 * height, 0.8 * height, 0.75 * width), (0.55 * height, height, 0.5 * width)]
      ]
      where
        ground = forestFloor angle
        width = slim * height / 100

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

-- | The first colour is for its grains, the second for when the noise is off.
makeRain :: Colour -> Colour -> IO Rain
makeRain grains smooth = do
  geo <- new "InstancedBufferGeometry" ()
  -- Triangles around a circle of radius 1, each with its number as z: the falling drop,
  -- its ripple, and the droplets that jump up.
  setAttribute geo "position" 3 (concat [[x, y, part] | part <- [0 .. 5], (x, y) <- [(-sqrt 3, -1), (sqrt 3, -1), (0, 2)]])
  hits <- perCopy geo "hit" (replicate (4 * dropCount) 0)
  surfaces <- perCopy geo "surface" (replicate (4 * dropCount) 0)
  clock <- new "Uniform" [0 :: Double]
  uniforms <- object ["time" := clock]
  drops <-
    newMesh geo
      =<< grained ["GRAIN_COLOUR" := glslColour grains, "COLOUR" := glslColour smooth, "SPEED" := show dropSpeed]
      =<< new "ShaderMaterial"
      =<< object
        [ "uniforms" := uniforms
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
    vec3 at;
    // The grains of a drop fall with it, and those of a ripple lie on the surface.
    vec2 grainAt = 99.0 * surface.ww + position.zz;

    if ( vPart == 0 ) {
      // It goes into the surface from its lower end on.
      float bottom = max( height, 0.0 );
      float top = height + 0.65;
      vDensity = top > 0.0 ? 0.7 : 0.0;
      at = hit.xyz + vec3( 0.0, position.y < 0.0 ? bottom : top, 0.0 );
      float width = max( 0.008, pixel );
      vDensity *= 0.008 / width;
      at += position.x * width * normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) );
      grainAt += vec2( position.x * width, at.y - height );
    } else if ( vPart == 1 ) {
      #ifdef GRAIN
        // Large enough for the grains to show a ring.
        float age = since / 1.2;
        float left = 1.0 - age;
        float radius = 0.3 + 0.3 * surface.w;
      #else
        float age = since / 0.9;
        float left = 0.9 * ( 1.0 - age ) * ( 1.0 - age );
        float radius = 0.14 + 0.16 * surface.w;
      #endif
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
      vec3 right = normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) );
      at += size * ( position.x * right + position.y * normalize( cross( toEye, right ) ) );
      grainAt += size * position.xy;
    }
    #ifdef GRAIN
      // Drops are too thin to be seen with few grains.
      if ( vPart != 1 ) vDensity = 2.4 * sqrt( vDensity );
    #endif
    vGrainAngle = 2.0 / ( projectionMatrix[ 1 ][ 1 ] * 750.0 );
    vGrainAt = vPart == 1 ? at : vec3( grainAt, 0.0 );
    vGrainNormal = vPart == 1 ? surface.xyz : vec3( 0.0, 0.0, 1.0 );
    vGrainEye = vPart == 1 ? cameraPosition : vec3( grainAt, away );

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
    #ifdef GRAIN
      // A crest near its edge, like a checkpoint's wave.
      return smoothstep( 0.45, 0.9, from ) * ( 1.0 - smoothstep( 0.9, 1.0, from ) );
    #else
      return ring( from, 0.88 ) + 0.5 * ring( from, 0.5 );
    #endif
  }

  void main() {
    float from = length( vAt );
    float share = vPart == 0 ? max( 0.5 - 0.5 * vAt.y, 0.0 ) * max( 1.0 - vAt.x * vAt.x, 0.0 )
      : vPart == 1 ? ripple( from )
      : 1.0 - smoothstep( 0.5, 1.0, from );
    #ifdef GRAIN
      gl_FragColor = vec4( GRAIN_COLOUR, share * vDensity );
    #else
      gl_FragColor = vec4( COLOUR, share * vDensity );
    #endif
    #include <fog_fragment>
  }
  """

-- | Sends the drops to the GPU that started to fall since the last frame, or all of them
-- when that was in another level, somewhere else or without rain.
drawRain :: Rain -> Bool -> Frame -> Motion -> Double -> IO ()
drawRain r newLevel f was time = do
  place r.drops (still <$ guard f.rain)
  when f.rain $ do
    setField r.clock "value" time
    send (max (lastDrop + 1) (newest - dropCount + 1))
  where
    send i = when (i <= newest) $ do
      let (at, hitTime, facing, random) = raindrop f.eye.y lowest centre below i
          slot = i `mod` dropCount
      setVertex r.hits slot at hitTime
      setVertex r.surfaces slot facing random
      send (i + 1)
    elsewhere = newLevel || not was.raining || norm (f.eye - was.lastEye) > 3
    dropsAt t = floor (t * fromIntegral dropsPerSecond) :: Int
    newest = dropsAt time
    lastDrop = if elsewhere then newest - dropCount else dropsAt was.time
    -- It takes about a second to come down to the player, who will be further by then.
    centre = if elsewhere then f.eye else f.eye + horizontal (speedOf (time - was.time) was.lastEye f.eye)
    -- Without a map, it falls on a ground that doesn't show.
    lowest = f.eye.y - (if f.picked then 40 else 1.6)
    below = [s.poly | f.picked, s <- solidsNear rainReach centre f.level]

-- | Those above and below a square around a point, by its reach to each side.
solidsNear :: Double -> Vec -> Level -> [Solid]
solidsNear reach middle level = [s | s <- level.solids, near (.x) s.poly, near (.z) s.poly]
  where
    near axis p = axis p.polyMin < axis middle + reach && axis p.polyMax > axis middle - reach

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

-- * Grass

-- | Tufts of grass around the player. The GPU draws the blades and moves them in the wind.
data Grass = Grass
  { tufts :: Object
  , roots :: JSVal
  -- ^ Where each tuft grows, and a random number from 0 to 1.
  , wind :: Object
  -- ^ The shader's time.
  }

-- | How many tufts there are along each side of the square around the player, and the
-- metres between them.
tuftsAcross :: Int
tuftsAcross = 104

tuftSpacing :: Double
tuftSpacing = 0.5

makeGrass :: (Role -> Colour) -> IO Grass
makeGrass colour = do
  geo <- new "InstancedBufferGeometry" ()
  -- Triangles, each with its number as z: the blades, and two that make a flower.
  let blade = [(-1, 0), (1, 0), (0, 1)]
      petals = [[(-0.87, -0.5), (0.87, -0.5), (0, 1)], [(0.87, 0.5), (-0.87, 0.5), (0, -1)]]
  setAttribute geo "position" 3 (concat [[x, y, part] | (part, corners) <- zip [0 ..] (replicate 5 blade ++ petals), (x, y) <- corners])
  roots <- perCopy geo "root" (replicate (4 * tuftsAcross * tuftsAcross) 0)
  wind <- new "Uniform" [0 :: Double]
  uniforms <- object ["time" := wind]
  let ground = blend 0.5 (colour Bg) (colour Bg1)
      colours =
        [ ("BASE", blend 0.1 ground (colour Green))
        , ("BLADE", blend 0.4 ground (colour Green))
        , ("OTHER_BLADE", blend 0.4 ground (colour Aqua))
        , ("PETAL", blend 0.2 (colour Fg) ground)
        , ("OTHER_PETAL", blend 0.4 (colour Purple) (colour Fg))
        , ("HEART", colour Orange)
        ]
  tufts <-
    newMesh geo
      =<< grained [name := glslColour c | (name, c) <- colours]
      =<< new "ShaderMaterial"
      =<< object ["uniforms" := uniforms, "vertexShader" := grassVertex, "fragmentShader" := grassFragment, "side" := doubleSide]
  setField tufts "frustumCulled" False
  pure Grass{tufts, roots, wind}

grassVertex :: MisoString
grassVertex =
  """
  uniform float time;
  attribute vec4 root;
  varying vec2 vAt;
  varying vec3 vColour;
  flat varying int vFlower;
  #include <fog_pars_vertex>

  void main() {
    int part = int( position.z );
    vFlower = part - 4;
    // A flower grows on the first blade of its tuft.
    float number = vFlower > 0 ? 0.0 : position.z;
    float flowers = step( fract( 91.7 * root.w ), 0.07 );
    vec3 random = fract( root.w * vec3( 7.3, 13.7, 23.1 ) + number * vec3( 0.618, 0.755, 0.570 ) );

    float angle = 6.2832 * random.x;
    vec3 outward = vec3( cos( angle ), 0.0, sin( angle ) );
    vec3 at = root.xyz + 0.32 * sqrt( random.y ) * outward;
    // Higher in some places than in others, and lower where it ends.
    float patches = 0.5 + 0.25 * sin( 0.31 * at.x + 0.9 * sin( 0.23 * at.z ) ) + 0.25 * sin( 0.27 * at.z + 1.3 * sin( 0.19 * at.x ) );
    float away = length( cameraPosition - at );
    float height = mix( 0.1, 0.26, patches ) * mix( 0.6, 1.2, random.z ) + 0.1 * flowers * step( number, 0.0 );
    height *= 1.0 - smoothstep( 15.0, 25.0, away );

    // Slow gusts run over the meadow, and the blades tremble in them.
    float gust = 0.5 + 0.5 * sin( 0.35 * at.x + 0.22 * at.z - 1.1 * time + 1.5 * sin( 0.13 * at.z - 0.2 * time ) );
    float sway = 0.12 + 0.4 * gust + 0.07 * gust * sin( 3.7 * time + 6.2832 * random.y );
    vec3 bend = 0.3 * outward + sway * vec3( 0.85, 0.0, 0.53 );
    // It gives way to the player's feet.
    vec3 aside = at - cameraPosition + vec3( 0.0, 1.6, 0.0 );
    bend += 1.2 * ( 1.0 - smoothstep( 0.2, 0.9, length( aside ) ) ) * normalize( vec3( aside.x, 0.0, aside.z ) + 1e-4 );
    vec3 tip = at + height * normalize( vec3( 0.0, 1.0, 0.0 ) + bend );

    vec3 toEye = cameraPosition - at;
    vec3 right = normalize( vec3( toEye.z, 0.0, - toEye.x ) + vec3( 1e-6, 0.0, 0.0 ) );
    // Never much thinner than a pixel, or it would flicker.
    float pixel = away / ( projectionMatrix[ 1 ][ 1 ] * 540.0 );
    vAt = position.xy;
    if ( vFlower > 0 ) {
      float size = 0.045 * flowers * step( 0.05, height );
      at = tip + size * ( position.x * right + position.y * normalize( cross( toEye, right ) ) );
      vColour = root.w < 0.5 ? PETAL : OTHER_PETAL;
    } else {
      at = mix( at, tip, position.y ) + position.x * max( 0.013, 0.6 * pixel ) * right;
      vColour = mix( BLADE, OTHER_BLADE, random.y );
    }
    vGrainAngle = 2.0 / ( projectionMatrix[ 1 ][ 1 ] * 750.0 );
    vGrainAt = vec3( 99.0 * random.xy + vec2( 0.013, height ) * position.xy, 0.0 );
    vGrainNormal = vec3( 0.0, 0.0, 1.0 );
    vGrainEye = vGrainAt + vec3( 0.0, 0.0, away );
    gl_Position = height > 0.0 ? projectionMatrix * viewMatrix * vec4( at, 1.0 ) : vec4( 2.0, 2.0, 2.0, 1.0 );
  }
  """

grassFragment :: MisoString
grassFragment =
  """
  varying vec2 vAt;
  varying vec3 vColour;
  flat varying int vFlower;
  #include <fog_pars_fragment>

  void main() {
    if ( vFlower > 0 ) {
      gl_FragColor = vec4( length( vAt ) < 0.3 ? HEART : vColour, 1.0 );
    } else {
      #ifdef GRAIN
        // The noise lets the ground through at the root.
        gl_FragColor = vec4( vColour, 0.2 + vAt.y );
      #else
        gl_FragColor = vec4( mix( BASE, vColour, vAt.y ), 1.0 );
      #endif
    }
    #include <fog_fragment>
  }
  """

-- | Sends the tufts to the GPU that came into the square around the player since the last
-- frame, or all of them in a new level. Each takes the place of one that left it.
drawGrass :: Grass -> Bool -> Frame -> Motion -> Double -> IO ()
drawGrass g newLevel f was time = do
  place g.tufts (still <$ guard f.grass)
  setField g.wind "value" time
  forM_ arrived $ \(i, j) ->
    let (root, random) = tuft below f.level.checkpoints i j in setVertex g.roots (i `mod` tuftsAcross * tuftsAcross + j `mod` tuftsAcross) root random
  where
    arrived = [(i, j) | i <- side (.x), j <- if i `elem` rows then side (.z) else columns]
    rows = arrivedOn (.x)
    columns = arrivedOn (.z)
    side axis = range (sideAt axis f.eye)
    arrivedOn axis = filter (\k -> newLevel || not (inRange (sideAt axis was.lastEye) k)) (side axis)
    sideAt axis eye = let first = floor (axis eye / tuftSpacing) - tuftsAcross `div` 2 in (first, first + tuftsAcross - 1) :: (Int, Int)
    below = solidsNear (tuftSpacing * fromIntegral tuftsAcross / 2 + 1) f.eye f.level

-- | Where the tuft of a cell grows, and a random number. It needs open ground: under a roof,
-- on a wall and in a checkpoint there is none, and it is far below.
tuft :: [Solid] -> [Checkpoint] -> Int -> Int -> (Vec, Double)
tuft below checkpoints i j = (V3 x ground z, w)
  where
    (u, g1) = uniformR (0, 1) (mkStdGen (i * 7919 + j * 104729))
    (v, g2) = uniformR (0, 1) g1
    (w, _) = uniformR (0, 1) g2
    x = tuftSpacing * (fromIntegral i + u)
    z = tuftSpacing * (fromIntegral j + v)
    ground
      | [(Ground, y)] <- [(s.material, y) | s <- below, Just (y, _) <- [topAt x z s.poly]], not (any (covers y) checkpoints) = y
      | otherwise = -1000
    covers y c = norm (V3 x y z - c.cpCentre) < c.cpRadius + 0.35

-- * Leaves and fireflies

-- | Leaves that drift on the wind and fireflies that wander about, all moved by the GPU at
-- the time of the 'wind'. They fill a box that repeats in all directions, so there are as
-- many wherever the player goes.
makeDrifting :: (Role -> Colour) -> Object -> IO Object
makeDrifting colour wind = do
  geo <- new "InstancedBufferGeometry" ()
  -- The left and the right half of a diamond, each with its number as z.
  setAttribute geo "position" 3 [0, 1, 0, -1, 0, 0, 0, -1, 0, 0, 1, 1, 1, 0, 1, 0, -1, 1]
  _ <- perCopy geo "random" (take (4 * 220) (randomRs (0, 1) (mkStdGen 1)))
  uniforms <- object ["time" := wind]
  drifting <-
    newMesh geo
      =<< grained
        [ "LEAF" := glslColour (blend 0.3 (colour Green) (colour Bg))
        , "OTHER_LEAF" := glslColour (blend 0.3 (colour Orange) (colour Bg))
        , "FIREFLY" := glslColour (blend 0.4 (colour Yellow) (colour Green))
        ]
      =<< new "ShaderMaterial"
      =<< object ["uniforms" := uniforms, "vertexShader" := driftingVertex, "fragmentShader" := driftingFragment, "transparent" := True, "depthWrite" := False, "side" := doubleSide]
  setField drifting "frustumCulled" False
  pure drifting

driftingVertex :: MisoString
driftingVertex =
  """
  uniform float time;
  attribute vec4 random;
  varying vec2 vAt;
  varying vec3 vColour;
  varying float vDensity;
  flat varying int vFirefly;
  #include <fog_pars_vertex>

  void main() {
    vFirefly = random.w < 0.5 ? 1 : 0;
    vAt = position.xy;
    vec3 turns = 6.2832 * random.xyz;
    vec3 moved = vFirefly == 1
      ? sin( time * ( 0.2 + 0.3 * random.zxy ) + turns ) + 0.3 * sin( time * ( 0.9 + random.yzx ) + turns.yzx )
      // Down and with the wind that bends the grass.
      : time * vec3( 0.85, -0.45, 0.53 ) + 0.5 * sin( time * ( 0.6 + 0.5 * random.zxy ) + turns );
    // Seen from the eye.
    const vec3 box = vec3( 34.0, 14.0, 34.0 );
    vec3 at = mod( random.xyz * box + moved - cameraPosition, box ) - 0.5 * box;
    float away = length( at );
    // Nothing in the player's face, and none where the box repeats.
    vec3 edge = smoothstep( 0.35, 0.5, abs( at ) / box );
    float size = smoothstep( 0.8, 2.5, away ) * ( 1.0 - max( edge.x, max( edge.y, edge.z ) ) );

    if ( vFirefly == 1 ) {
      size *= 0.32;
      vColour = FIREFLY;
      // It glows up and fades away.
      vDensity = smoothstep( 0.1, 1.0, 0.5 + 0.5 * sin( time * ( 0.7 + 0.7 * random.y ) + turns.z ) );
      vec3 right = normalize( vec3( at.z, 0.0, - at.x ) + vec3( 1e-6, 0.0, 0.0 ) );
      at += size * ( position.x * right + position.y * normalize( cross( at, right ) ) );
    } else {
      size *= 0.1;
      // One half is in the shade.
      vColour = ( random.x < 0.5 ? LEAF : OTHER_LEAF ) * ( 1.0 - 0.2 * position.z );
      vDensity = 1.0;
      // It turns around slowly, and rocks.
      vec2 angle = time * ( 0.5 + random.yz ) + turns.xy;
      vec3 along = normalize( vec3( cos( angle.x ), 0.7 * sin( angle.y ), sin( angle.x ) ) );
      vec3 side = normalize( cross( along, vec3( 0.8 * sin( angle.y ), 1.0, 0.8 * cos( angle.y ) ) ) );
      at += size * ( position.y * along + 0.45 * position.x * side + 0.25 * abs( position.x ) * cross( side, along ) );
    }
    vGrainAngle = 2.0 / ( projectionMatrix[ 1 ][ 1 ] * 750.0 );
    vGrainAt = vec3( 99.0 * random.xy + size * position.xy, 0.0 );
    vGrainNormal = vec3( 0.0, 0.0, 1.0 );
    vGrainEye = vGrainAt + vec3( 0.0, 0.0, away );
    gl_Position = projectionMatrix * viewMatrix * vec4( cameraPosition + at, 1.0 );
  }
  """

driftingFragment :: MisoString
driftingFragment =
  """
  varying vec2 vAt;
  varying vec3 vColour;
  varying float vDensity;
  flat varying int vFirefly;
  #include <fog_pars_fragment>

  void main() {
    // The largest circle in the diamond.
    float from = 1.4142 * length( vAt );
    float glow = max( 1.0 - from, 0.0 );
    gl_FragColor = vec4( vColour, vDensity * ( vFirefly == 1 ? 0.5 * glow * glow + 1.0 - smoothstep( 0.12, 0.2, from ) : 1.0 ) );
    #include <fog_fragment>
  }
  """

-- * Waves

-- | How far a checkpoint's wave runs, in the checkpoint's radii.
waveReach :: Double
waveReach = 2.2

-- | How much of a wave's time has passed after some seconds: from 0 to 1 while it runs.
waveAge :: Double -> Double
waveAge = (/ 0.7)

type Wave = (Object, Paint)

-- | A ring of noise with a crest near its edge, that runs outward over the ground.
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
  { held :: Object
  , gray :: Object
  -- ^ In its place while the run stands still.
  , tip :: Tip
  }

-- | The wand's tip, and where the end of the wand points (it may be crooked), in the
-- wand's space.
data Tip = Tip {point :: Vec, along :: Vec}

-- | In camera space.
wandBase :: Vec
wandBase = V3 0.82 (-0.52) (-0.55)

wandLength :: Double
wandLength = 0.62

wandRest :: Quaternion
wandRest = fromUnitVectors up (normalize (V3 0.3 (-0.17) (-0.85) - wandBase))

-- | The model that web/index.html loads (web/models/README.md), painted and scaled to
-- 'wandLength'. The beam starts at its @Tip@.
makeWand :: (Role -> Colour) -> IO Wand
makeWand colour = do
  -- 'await' is lazy.
  model <- evaluate =<< await =<< jsg "wand"
  call_ model "removeFromParent" ()
  call_ model "updateMatrixWorld" [True]
  parts <- descendants model
  names <- mapM (`get` "name") parts
  marked <- forM [o | (o, name) <- zip parts names, "tip" `isPrefixOf` map toLower (fromMisoString name)] $ \o ->
    vec3 =<< call o "getWorldPosition" [new "Vector3" () :: IO Object]
  points <- concat <$> mapM vertices parts
  let top = fromMaybe up (listToMaybe (marked ++ sortOn (negate . (.y)) points))
      -- From the middle of the last fifth of the wand to its tip.
      end = filter (\p -> norm (p - top) < norm top / 5) points
      along = normOr up (top - sum end ^/ fromIntegral (max 1 (length end)))
      scale = wandLength / norm top
  modelScale <- model ! "scale"
  call_ modelScale "multiplyScalar" [scale]

  let painted paintColour = do
        material <- new "MeshLambertMaterial" =<< object ["color" := paintColour, "flatShading" := True]
        paint <- shaded [] (map (colour . fst) roles) paintColour material
        copy <- call model "clone" ()
        copied <- descendants copy
        forM_ copied $ \o -> do
          setField o "material" paint
          setField o "renderOrder" (2 :: Int) -- Over a checkpoint that shows through walls.
        group <- new "Group" ()
        group <$ call_ group "add" [copy]
  held <- painted (colour Wood)
  -- Bluish, or the cream light would turn it olive.
  gray <- painted (blend 0.7 (colour Gray) 0x7d86a8)
  pure Wand{held, gray, tip = Tip{point = scale *^ top, along}}

-- | Where the vertices of a mesh are in the world. None for other objects.
vertices :: JSVal -> IO [Vec]
vertices o =
  isUndefined (o ! "isMesh") >>= \case
    True -> pure []
    False -> do
      positions <- o ! "geometry" ! "attributes" ! "position"
      count :: Int <- get positions "count"
      forM [0 .. count - 1] $ \i -> do
        p <- call (new "Vector3" () :: IO Object) "fromBufferAttribute" (positions, i)
        vec3 =<< call p "applyMatrix4" [o ! "matrixWorld"]

descendants :: JSVal -> IO [JSVal]
descendants o = do
  children <- get o "children"
  (o :) . concat <$> mapM descendants (children :: [JSVal])

vec3 :: (ToObject o) => o -> IO Vec
vec3 v = V3 <$> get v "x" <*> get v "y" <*> get v "z"

-- * How the wand moves

-- | The rotation of the wand and the target crystal's angle when a GA starts: how much is
-- left of the wiggle, from 1 to 0, and its angle now.
wiggleOf :: Frame -> (Double, Double)
wiggleOf f = (left, 0.3 * left * sin (20 * (1 - left)))
  where
    left = maybe 0 (\t -> max 0 (1 - t / 0.45)) f.sinceGa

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
onWand f hand p = f.eye + rotate f.view (wandBase + rotate hand p)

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
speedOf dt a b = v ^* min 1 (20 / max 1 (norm v))
  where
    v = (b - a) ^/ max 0.001 dt

-- | The rotation of something that points along a direction and leans.
leant :: Vec -> Sway -> Quaternion
leant along sway = fromUnitVectors along (normOr along (along + sway.lean))

-- * The leaf

-- | A leaf on the wand while a bhop is stored. It falls off when the bhop is used.
data Leaf = Leaf
  { blade :: Object
  , halves :: [Paint]
  , growth :: Texture
  -- ^ Slides along the leaf to show it from its root to its tip.
  }

-- | A leaf that points down from the origin, in two greens.
makeLeaf :: Colour -> IO Leaf
makeLeaf green = do
  blade <- new "Group" ()
  setField blade "renderOrder" (2 :: Int) -- Over the waves.
  growth <- linearMask [(0.4, 0), (0.6, 1)]
  halves <- forM [(1, green), (-1, blend 0.2 green 0)] $ \(side, colour) -> do
    paint <- sheer colour ["alphaMap" := growth, "side" := doubleSide, "forceSinglePass" := True]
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

-- | On top of the stick of web/models/wand.glb, just below its fork, in the wand's space.
leafRoot :: Vec
leafRoot = V3 0 0.275 (-0.05)

leafLength :: Double
leafLength = 0.15

-- | Moves the leaf on by some seconds, from the eye in the last frame and where its root is
-- on the wand. It grows in 0.35 s and falls for 0.8 s.
moveLeaf :: Double -> Frame -> Vec -> Vec -> LeafState -> LeafState
moveLeaf dt f eyeWas root was
  | f.bhopStored && was.fallen > 0 = LeafState{bend = resting root, from = root - f.eye, falling = 0, grown = 0, fallen = 0}
  | f.bhopStored = was{bend = swaying leafSway dt root was.bend, from = root - f.eye, grown = min 1 (was.grown + step / 0.35)}
  | otherwise = was{falling, from = was.from + step *^ falling, fallen = min 1 (was.fallen + step / 0.8)}
  where
    step = min 0.05 dt
    -- Mostly carried along with the player, or it would be gone at once.
    falling = was.falling + step *^ (V3 0 (-3) 0 - 0.25 *^ speedOf dt eyeWas f.eye - 2 *^ was.falling)

drawLeaf :: Leaf -> Frame -> LeafState -> IO ()
drawLeaf leaf f l = do
  place leaf.blade (still{at = f.eye + l.from, turn = leant (rotate hanging (V3 0 (-1) 0)) l.bend <> hanging <> flutter} <$ guard (l.fallen < 1))
  -- 'polygons' has 10 m to a texture unit. The leaf is as long as 0.4 of the texture.
  setCoordinates leaf.growth 0 (-(4 / leafLength)) 0 (0.6 * (1 - l.grown))
  forM_ leaf.halves (`setOpacity` (1 - l.fallen ^ (2 :: Int)))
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
motionless time =
  Motion
    { time
    , lastEye = 0
    , raining = False
    , aim = wandRest
    , swayNow = resting 0
    , hand = wandRest
    , leafNow = LeafState{bend = resting 0, from = 0, falling = 0, grown = 0, fallen = 1}
    }

advance :: Tip -> Double -> Frame -> Motion -> Motion
advance tip time f was =
  Motion
    { time
    , lastEye = f.eye
    , raining = f.rain
    , aim
    , swayNow
    , hand
    , leafNow = moveLeaf dt f was.lastEye (onWand f hand leafRoot) was.leafNow
    }
  where
    dt = time - was.time
    -- The tip points at the crystal, not the whole wand, which is crooked.
    aimed = maybe wandRest (\b -> aiming tip.point tip.along wandRest (rotate (conjugate f.view) (b - f.eye) - wandBase)) f.target
    aim = between was.aim aimed 0.25
    steady = strike f <> aim
    along = rotate (f.view <> steady) up
    swayNow = swaying wandSway dt (f.eye + rotate f.view wandBase + wandLength *^ along) was.swayNow
    hand = conjugate f.view <> leant along swayNow <> f.view <> steady <> axisAngle (V3 0 0 1) (snd (wiggleOf f))

-- * Drawing

draw :: Scene3D -> Frame -> IO ()
draw s f = do
  old <- readIORef s.drawn
  window <- windowSize
  when (old.window /= window) $ resize s window
  when (old.noisy /= Just f.noise) $ setGrain s.scene f.noise
  time <- (/ 1000) <$> Miso.FFI.now
  place s.camera (Just still{at = f.eye, turn = f.view})
  drawRain s.rainfall (f.picked && Just f.levelNumber /= ((.shown) <$> old.levelView)) f old.motion time
  let now = old{window, noisy = Just f.noise}
  writeIORef s.drawn
    =<< if f.picked
      then drawLevel s f time old now
      else pure now{motion = old.motion{time, lastEye = f.eye, raining = f.rain}}
  render s.renderer s.scene s.camera

-- | Moves everything but the rain. Takes what the last frame drew, and that with this frame's
-- window and noise.
drawLevel :: Scene3D -> Frame -> Double -> Drawn -> Drawn -> IO Drawn
drawLevel s f time old now = do
  p <- maybe (makeProps s <* setGrain s.scene f.noise) pure old.props
  before <- levelFor s.scene p.paints f old.levelView
  let was = old.motion
      newLevel = Just f.levelNumber /= ((.shown) <$> old.levelView)
      motion = advance p.wand.tip time f was
      lv = comeAndGo time (time - was.time) f before
  when (isNothing old.props || old.window /= now.window) $ setField p.starPaint "size" (fromIntegral (snd now.window) / 500 :: Double)
  drawGrass p.meadow newLevel f was time
  place p.drifting (still <$ guard f.leaves)
  -- In the fog, so what is almost lost in it doesn't hide them.
  place p.sky (Just still{at = f.eye, size = 95})
  setOpacity p.starPaint time
  place p.horizon (Just still{at = f.eye})
  unless (isJust before.settled && before.settled == lv.settled) $ sequence_ (zipWith3 dissolve lv.dissolves before.presences lv.presences)
  forM_ (listToMaybe (drop f.checkpoint f.level.checkpoints)) $ \c -> do
    let age = waveAge (checkpointSpeed * (time - snd lv.reached))
        run behind wave = runWave wave c.cpCentre (c.cpRadius * waveReach * (age - behind)) (age - behind)
        -- 'polygons' has 10 m to a texture unit.
        k = 5 / (c.cpRadius * waveReach * max 0.06 age)
        hole = fst . p.paints.circles
    setCoordinates (hole f.checkpoint) k k 0.5 0.5
    -- All of the next one is at the texture's corner, outside the hole.
    setCoordinates (hole (f.checkpoint + 1)) 0 0 0 0
    zipWithM_ run [0, 0.3] p.checkpointWaves
  -- It keeps up with the player, who would outrun it.
  let (ground, bhopAge) = maybe (0, 1) (fmap waveAge) f.bhop
  runWave p.bhopWave (withY ground f.eye) (6 * (1 - (1 - bhopAge) ^ (2 :: Int))) bhopAge
  -- The outline of an ellipsoid: tall from the side, round from above and below.
  let glowAt crystal = still{at = crystal, size = V3 1.9 (norm (V3 (2.5 * x) (1.9 * y) (2.5 * z))) (twinkle time)}
        where
          V3 x y z = normOr up (f.eye - crystal)
  place p.halo (glowAt <$> aimedAt f)
  forM_ [(p.wand.held, not f.skipped), (p.wand.gray, f.skipped)] $ \(wand, shows) ->
    place wand (still{at = wandBase, turn = motion.hand} <$ guard shows)
  drawLeaf p.leaf f motion.leafNow
  let start = onWand f motion.hand p.wand.tip.point
      beamTo end = still{at = start + 0.5 *^ way, turn = fromUnitVectors up (normalize way), size = V3 0.035 (norm way) 0.035}
        where
          way = end - start
  place p.beam (beamTo <$> f.beamed)
  pure now{props = Just p, levelView = Just lv, motion}

-- | Draws the first frame, without the wand and zoomed in, as the data URL of a WebP image.
picture :: Scene3D -> Frame -> IO MisoString
picture s f = do
  setField s.camera "zoom" (2 :: Double)
  -- This makes the wand.
  draw s f
  call_ s.camera "clear" ()
  draw s f
  fromJSValUnchecked =<< call (s.renderer ! "domElement") "toDataURL" ("image/webp" :: MisoString, 0.9 :: Double)

resize :: Scene3D -> (Int, Int) -> IO ()
resize s (w, h) = do
  call_ s.renderer "setSize" (w, h)
  setField s.camera "aspect" (fromIntegral w / fromIntegral h :: Double)
  call_ s.camera "updateProjectionMatrix" ()
