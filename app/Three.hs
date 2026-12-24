{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Types for the parts of three.js the game uses, so a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three (
  -- * Making objects
  new,
  newMesh,
  newPerspectiveCamera,
  floats,
  setVertex,

  -- * Properties
  Property,
  (.=),
  setPosition,
  setQuaternion,
  setScale,
  setRepeat,
  setOffset,
  value,

  -- * Rendering
  setSize,
  render,
  dispose,
  keep,
  copyOf,
  setGrain,

  -- * Classes
  Object3D (..),
  Material (..),

  -- * Types
  WebGLRenderer (..),
  Scene (..),
  PerspectiveCamera (..),
  Group (..),
  Mesh (..),
  Points (..),
  Sprite (..),
  HemisphereLight (..),
  DirectionalLight (..),
  BufferGeometry (..),
  MeshBasicMaterial (..),
  MeshLambertMaterial (..),
  SpriteMaterial (..),
  PointsMaterial (..),
  ShaderMaterial (..),
  Uniform (..),
  InstancedBufferAttribute (..),
  CanvasTexture (..),
  Color (..),
  Fog (..),
) where

import Control.Monad (void)
import Data.Coerce (Coercible, coerce)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import Miso.DSL (JSVal, ToArgs, ToJSVal, ToObject, jsg, (!), (#))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)
import Mparkour.Math (Quaternion (..), Vec (..))

-- | Things that can be placed in the scene.
class (Coercible o JSVal, ToObject o, ToJSVal o) => Object3D o where
  visible, frustumCulled :: Property o Bool
  visible = Property jsVisible
  frustumCulled = Property jsFrustumCulled

-- | What a mesh is painted with.
class (Coercible m JSVal, ToObject m, ToJSVal m) => Material m where
  opacity :: Property m Double
  opacity = Property jsOpacity
  depthWrite, forceSinglePass :: Property m Bool
  depthWrite = Property jsDepthWrite
  forceSinglePass = Property jsForceSinglePass

newtype WebGLRenderer = WebGLRenderer JSVal
  deriving newtype (ToObject, ToJSVal)

newtype Scene = Scene JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype PerspectiveCamera = PerspectiveCamera JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype Group = Group JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype Mesh = Mesh JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype Points = Points JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype Sprite = Sprite JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype HemisphereLight = HemisphereLight JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

newtype DirectionalLight = DirectionalLight JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Object3D)

-- | Any geometry: three.js's @SphereGeometry@ and the like are subclasses.
newtype BufferGeometry = BufferGeometry JSVal
  deriving newtype (ToObject, ToJSVal)

newtype MeshBasicMaterial = MeshBasicMaterial JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Material)

newtype MeshLambertMaterial = MeshLambertMaterial JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Material)

newtype SpriteMaterial = SpriteMaterial JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Material)

newtype PointsMaterial = PointsMaterial JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Material)

newtype ShaderMaterial = ShaderMaterial JSVal
  deriving newtype (ToObject, ToJSVal)
  deriving anyclass (Material)

-- | A number that a 'ShaderMaterial' gets, the same for everything it paints.
newtype Uniform = Uniform JSVal
  deriving newtype (ToObject, ToJSVal)

-- | Four numbers for each copy of a mesh.
newtype InstancedBufferAttribute = InstancedBufferAttribute JSVal
  deriving newtype (ToObject, ToJSVal)

newtype CanvasTexture = CanvasTexture JSVal
  deriving newtype (ToObject, ToJSVal)

newtype Color = Color JSVal
  deriving newtype (ToObject, ToJSVal)

newtype Fog = Fog JSVal
  deriving newtype (ToObject, ToJSVal)

-- | @new THREE[name](...args)@, wrapped in its type:
-- @new BufferGeometry \"CircleGeometry\" (radius, segments)@. With 'id' it
-- stays a plain 'JSVal', for classes without a type here.
new :: (ToArgs args) => (JSVal -> a) -> MisoString -> args -> IO a
new wrap name args = do
  constr <- jsg "THREE" ! name
  wrap <$> DSL.new constr args

newMesh :: (Material m) => BufferGeometry -> m -> IO Mesh
newMesh geometry material = new Mesh "Mesh" (geometry, material)

-- | Vertical field of view (degrees), aspect ratio, and the near and far planes.
newPerspectiveCamera :: Double -> Double -> Double -> Double -> IO PerspectiveCamera
newPerspectiveCamera fov aspect near far = new PerspectiveCamera "PerspectiveCamera" (fov, aspect, near, far)

-- | A @Float32Array@ of these numbers, made in one call however many there are.
floats :: [Double] -> IO JSVal
floats xs = withArrayLen xs (flip jsFloats)

-- | Changes the numbers of one copy of a mesh.
setVertex :: InstancedBufferAttribute -> Int -> Vec -> Double -> IO ()
setVertex (InstancedBufferAttribute a) i (V3 x y z) = jsVertex a i x y z

-- | A property that objects of type @o@ have, holding an @a@: how to set it.
newtype Property o a = Property (JSVal -> a -> IO ())

-- | Sets a property: @(opacity .= 0.5) material@.
(.=) :: (Coercible o JSVal) => Property o a -> a -> o -> IO ()
(Property set .= a) o = set (coerce o) a

infixr 4 .=

setPosition, setScale :: (Object3D o) => o -> Vec -> IO ()
setPosition o (V3 x y z) = jsPosition (coerce o) x y z
setScale o (V3 x y z) = jsScale (coerce o) x y z

setQuaternion :: (Object3D o) => o -> Quaternion -> IO ()
setQuaternion o (Quaternion w (V3 x y z)) = jsQuaternion (coerce o) x y z w

value :: Property Uniform Double
value = Property jsValue

-- | How often a texture repeats over a unit of its coordinates, and where it starts.
setRepeat, setOffset :: CanvasTexture -> Double -> Double -> IO ()
setRepeat (CanvasTexture t) = jsRepeat t
setOffset (CanvasTexture t) = jsOffset t

-- | Width and height of the canvas, in CSS pixels.
setSize :: WebGLRenderer -> Int -> Int -> IO ()
setSize renderer width height = void (renderer # "setSize" $ (width, height, True))

render :: WebGLRenderer -> Scene -> PerspectiveCamera -> IO ()
render (WebGLRenderer renderer) (Scene scene) (PerspectiveCamera camera) = jsRender renderer scene camera

-- | Frees the GPU's memory of everything in a group (three.js doesn't), but not of what
-- there is to 'keep'.
dispose :: Group -> IO ()
dispose (Group g) = jsDispose g

-- | Marks a geometry, material or texture as used by more than one group.
keep :: (Coercible o JSVal) => o -> IO ()
keep = jsKeep . coerce

-- | A material with the same looks, with properties of its own. They share their defines.
copyOf :: (Material m) => m -> IO m
copyOf m = coerce <$> jsCopy (coerce m)

-- | Turns the noise ("Grain") of an object and everything in it on or off. Does nothing to
-- materials that never had it.
setGrain :: (Object3D o) => Bool -> o -> IO ()
setGrain on o = jsSetGrain (coerce o) on

-- * What 'Render.draw' sets every frame

-- Each is one call from wasm to JS. Miso's DSL makes ten or more for the same: one
-- for every string, number, argument list and lookup. Hundreds of those a frame cost
-- more time than everything else in it.
#ifdef wasm32_HOST_ARCH
foreign import javascript unsafe "$1.visible = !!$2" jsVisible :: JSVal -> Bool -> IO ()
foreign import javascript unsafe "$1.render($2, $3)" jsRender :: JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "$1.frustumCulled = !!$2" jsFrustumCulled :: JSVal -> Bool -> IO ()
foreign import javascript unsafe "$1.opacity = $2" jsOpacity :: JSVal -> Double -> IO ()
foreign import javascript unsafe "$1.depthWrite = !!$2" jsDepthWrite :: JSVal -> Bool -> IO ()
foreign import javascript unsafe "$1.forceSinglePass = !!$2" jsForceSinglePass :: JSVal -> Bool -> IO ()
foreign import javascript unsafe "$1.position.set($2, $3, $4)" jsPosition :: JSVal -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.scale.set($2, $3, $4)" jsScale :: JSVal -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.quaternion.set($2, $3, $4, $5)" jsQuaternion :: JSVal -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.value = $2" jsValue :: JSVal -> Double -> IO ()
foreign import javascript unsafe "$1.setXYZW($2, $3, $4, $5, $6); $1.addUpdateRange(4 * $2, 4); $1.needsUpdate = true" jsVertex :: JSVal -> Int -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.repeat.set($2, $3)" jsRepeat :: JSVal -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.offset.set($2, $3)" jsOffset :: JSVal -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.traverse(o => [o.geometry, o.material?.alphaMap, o.material].forEach(x => x?.kept || x?.dispose()))" jsDispose :: JSVal -> IO ()
foreign import javascript unsafe "$1.kept = true" jsKeep :: JSVal -> IO ()
foreign import javascript unsafe "Object.assign($1.clone(), { defines: $1.defines })" jsCopy :: JSVal -> IO JSVal
foreign import javascript unsafe "$1.traverse(o => { const m = o.material; if (m?.defines && 'GRAIN' in m.defines) { m.defines.GRAIN = !!$2; m.needsUpdate = true; } })" jsSetGrain :: JSVal -> Bool -> IO ()
foreign import javascript unsafe "new Float32Array(new Float64Array(__exports.memory.buffer, $1, $2))" jsFloats :: Ptr Double -> Int -> IO JSVal
#else
-- Native builds are only for the editor and the linters.
jsVisible, jsFrustumCulled, jsDepthWrite, jsForceSinglePass :: JSVal -> Bool -> IO ()
jsVisible _ _ = pure ()
jsFrustumCulled _ _ = pure ()
jsDepthWrite _ _ = pure ()
jsForceSinglePass _ _ = pure ()

jsRender :: JSVal -> JSVal -> JSVal -> IO ()
jsRender _ _ _ = pure ()

jsOpacity, jsValue :: JSVal -> Double -> IO ()
jsOpacity _ _ = pure ()
jsValue _ _ = pure ()

jsVertex :: JSVal -> Int -> Double -> Double -> Double -> Double -> IO ()
jsVertex _ _ _ _ _ _ = pure ()

jsRepeat, jsOffset :: JSVal -> Double -> Double -> IO ()
jsRepeat _ _ _ = pure ()
jsOffset _ _ _ = pure ()

jsPosition, jsScale :: JSVal -> Double -> Double -> Double -> IO ()
jsPosition _ _ _ _ = pure ()
jsScale _ _ _ _ = pure ()

jsQuaternion :: JSVal -> Double -> Double -> Double -> Double -> IO ()
jsQuaternion _ _ _ _ _ = pure ()

jsDispose :: JSVal -> IO ()
jsDispose _ = pure ()

jsKeep :: JSVal -> IO ()
jsKeep _ = pure ()

jsCopy :: JSVal -> IO JSVal
jsCopy = pure

jsSetGrain :: JSVal -> Bool -> IO ()
jsSetGrain _ _ = pure ()

jsFloats :: Ptr Double -> Int -> IO JSVal
jsFloats _ _ = DSL.toJSVal ([] :: [Double])
#endif
