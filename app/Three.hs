{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Types for the parts of three.js the game uses, so a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three (
  -- * Objects
  Obj,
  Object3D,
  Material,
  Mesh,
  Group,
  Sprite,
  Geometry,
  Texture,
  new,
  newGeometry,
  newMesh,
  add,
  floats,
  copyOf,
  keep,
  dispose,

  -- * Properties
  setVisible,
  setPosition,
  setQuaternion,
  setScale,
  setOpacity,
  setSinglePass,
  setRepeat,
  setOffset,
  setUniform,
  setVertex,
  setGrain,

  -- * Rendering
  render,
) where

import Control.Monad (void)
import Data.Coerce (coerce)
import Data.Proxy (Proxy (..))
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Miso.DSL (JSVal, ToArgs, ToJSVal, ToObject, jsg, setField, (!))
import Miso.DSL qualified as DSL
import Miso.String (MisoString, ms)
import Mparkour.Math (Quaternion (..), Vec (..))

-- | An object of the three.js class with this name.
newtype Obj (name :: Symbol) = Obj JSVal
  deriving newtype (ToObject, ToJSVal)

type Mesh = Obj "Mesh"

type Group = Obj "Group"

type Sprite = Obj "Sprite"

type Geometry = Obj "BufferGeometry"

type Texture = Obj "CanvasTexture"

-- | What can be placed in the scene.
class Object3D (name :: Symbol)

instance Object3D "Scene"

instance Object3D "PerspectiveCamera"

instance Object3D "Group"

instance Object3D "Mesh"

instance Object3D "Points"

instance Object3D "Sprite"

instance Object3D "HemisphereLight"

instance Object3D "DirectionalLight"

-- | What a mesh is painted with.
class Material (name :: Symbol)

instance Material "MeshBasicMaterial"

instance Material "MeshLambertMaterial"

instance Material "SpriteMaterial"

instance Material "PointsMaterial"

instance Material "ShaderMaterial"

-- | @new "Mesh" args@ is @new THREE.Mesh(...args)@.
new :: forall name -> (KnownSymbol name, ToArgs args) => args -> IO (Obj name)
new name args = do
  constr <- jsg "THREE" ! (ms (symbolVal (Proxy @name)) :: MisoString)
  Obj <$> DSL.new constr args

-- | An object of a subclass of three.js's @BufferGeometry@.
newGeometry :: forall name -> (KnownSymbol name, ToArgs args) => args -> IO Geometry
newGeometry name args = coerce <$> new name args

newMesh :: (Material m) => Geometry -> Obj m -> IO Mesh
newMesh geometry material = new "Mesh" (geometry, material)

add :: (Object3D parent, Object3D child) => Obj parent -> Obj child -> IO ()
add parent child = void (parent DSL.# "add" $ [child])

-- | A @Float32Array@ of these numbers, made in one call however many there are.
floats :: [Double] -> IO JSVal
floats xs = withArrayLen xs (flip jsFloats)

-- | A material with the same looks, with properties of its own. They share their defines.
copyOf :: (Material m) => Obj m -> IO (Obj m)
copyOf = jsCopy

-- | Marks a geometry, material or texture as used by more than one group.
keep :: Obj a -> IO ()
keep o = setField o "kept" True

-- | Frees the GPU's memory of everything in a group (three.js doesn't), but not of what
-- there is to 'keep'.
dispose :: Group -> IO ()
dispose = jsDispose

setVisible :: (Object3D o) => Obj o -> Bool -> IO ()
setVisible = jsVisible

setPosition, setScale :: (Object3D o) => Obj o -> Vec -> IO ()
setPosition o (V3 x y z) = jsPosition o x y z
setScale o (V3 x y z) = jsScale o x y z

setQuaternion :: (Object3D o) => Obj o -> Quaternion -> IO ()
setQuaternion o (Quaternion w (V3 x y z)) = jsQuaternion o x y z w

setOpacity :: (Material m) => Obj m -> Double -> IO ()
setOpacity = jsOpacity

setSinglePass :: (Material m) => Obj m -> Bool -> IO ()
setSinglePass = jsSinglePass

-- | How often a texture repeats over a unit of its coordinates, and where it starts.
setRepeat, setOffset :: Texture -> Double -> Double -> IO ()
setRepeat = jsRepeat
setOffset = jsOffset

setUniform :: Obj "Uniform" -> Double -> IO ()
setUniform = jsValue

-- | Changes the four numbers of one copy of a mesh.
setVertex :: Obj "InstancedBufferAttribute" -> Int -> Vec -> Double -> IO ()
setVertex o i (V3 x y z) = jsVertex o i x y z

-- | Turns the noise ("Grain") of an object and everything in it on or off, where there is any.
setGrain :: (Object3D o) => Obj o -> Bool -> IO ()
setGrain = jsSetGrain

render :: Obj "WebGLRenderer" -> Obj "Scene" -> Obj "PerspectiveCamera" -> IO ()
render = jsRender

-- Each is one call from wasm to JS. Miso's DSL makes ten or more for the same, too slow for
-- what is set hundreds of times a frame.
#ifdef wasm32_HOST_ARCH
foreign import javascript unsafe "$1.visible = !!$2" jsVisible :: Obj a -> Bool -> IO ()
foreign import javascript unsafe "$1.render($2, $3)" jsRender :: Obj a -> Obj b -> Obj c -> IO ()
foreign import javascript unsafe "$1.opacity = $2" jsOpacity :: Obj a -> Double -> IO ()
foreign import javascript unsafe "$1.forceSinglePass = !!$2" jsSinglePass :: Obj a -> Bool -> IO ()
foreign import javascript unsafe "$1.position.set($2, $3, $4)" jsPosition :: Obj a -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.scale.set($2, $3, $4)" jsScale :: Obj a -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.quaternion.set($2, $3, $4, $5)" jsQuaternion :: Obj a -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.value = $2" jsValue :: Obj a -> Double -> IO ()
foreign import javascript unsafe "$1.setXYZW($2, $3, $4, $5, $6); $1.addUpdateRange(4 * $2, 4); $1.needsUpdate = true" jsVertex :: Obj a -> Int -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.repeat.set($2, $3)" jsRepeat :: Obj a -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.offset.set($2, $3)" jsOffset :: Obj a -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.traverse(o => [o.geometry, o.material?.alphaMap, o.material].forEach(x => x?.kept || x?.dispose()))" jsDispose :: Obj a -> IO ()
foreign import javascript unsafe "Object.assign($1.clone(), { defines: $1.defines })" jsCopy :: Obj a -> IO (Obj a)
foreign import javascript unsafe "$1.traverse(o => { const m = o.material; if (m?.defines && 'GRAIN' in m.defines) { m.defines.GRAIN = !!$2; m.needsUpdate = true; } })" jsSetGrain :: Obj a -> Bool -> IO ()
foreign import javascript unsafe "new Float32Array(new Float64Array(__exports.memory.buffer, $1, $2))" jsFloats :: Ptr Double -> Int -> IO JSVal
#else
-- Native builds are only for the editor and the linters.
jsVisible, jsSinglePass, jsSetGrain :: Obj a -> Bool -> IO ()
jsVisible = mempty
jsSinglePass = mempty
jsSetGrain = mempty

jsRender :: Obj a -> Obj b -> Obj c -> IO ()
jsRender = mempty

jsOpacity, jsValue :: Obj a -> Double -> IO ()
jsOpacity = mempty
jsValue = mempty

jsVertex :: Obj a -> Int -> Double -> Double -> Double -> Double -> IO ()
jsVertex = mempty

jsRepeat, jsOffset :: Obj a -> Double -> Double -> IO ()
jsRepeat = mempty
jsOffset = mempty

jsPosition, jsScale :: Obj a -> Double -> Double -> Double -> IO ()
jsPosition = mempty
jsScale = mempty

jsQuaternion :: Obj a -> Double -> Double -> Double -> Double -> IO ()
jsQuaternion = mempty

jsDispose :: Obj a -> IO ()
jsDispose = mempty

jsCopy :: Obj a -> IO (Obj a)
jsCopy = pure

jsFloats :: Ptr Double -> Int -> IO JSVal
jsFloats _ _ = DSL.toJSVal ([] :: [Double])
#endif
