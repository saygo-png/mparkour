{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Types for the parts of three.js the game uses, so a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three (
  -- * Making objects
  new,
  newMesh,
  newPerspectiveCamera,

  -- * Properties
  Property,
  (.=),
  (^.),
  color,

  -- * Rendering
  setSize,
  render,

  -- * Classes
  Object3D (..),
  Material (..),

  -- * Types
  WebGLRenderer (..),
  Scene (..),
  PerspectiveCamera (..),
  Group (..),
  Mesh (..),
  Sprite (..),
  HemisphereLight (..),
  DirectionalLight (..),
  BufferGeometry (..),
  MeshBasicMaterial (..),
  MeshLambertMaterial (..),
  SpriteMaterial (..),
  CanvasTexture (..),
  Color (..),
  Fog (..),
) where

import Control.Monad (void)
import Miso.DSL (FromJSVal (..), JSVal, ToArgs, ToJSVal, ToObject, fromJSValUnchecked, jsg, setField, (!), (#))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)

-- | Things that can be placed in the scene.
class (ToObject o, ToJSVal o) => Object3D o where
  visible, frustumCulled :: Property o Bool
  visible = Property "visible"
  frustumCulled = Property "frustumCulled"

-- | What a mesh is painted with.
class (ToObject m, ToJSVal m) => Material m where
  opacity :: Property m Double
  opacity = Property "opacity"
  depthWrite :: Property m Bool
  depthWrite = Property "depthWrite"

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

newtype CanvasTexture = CanvasTexture JSVal
  deriving newtype (ToObject, ToJSVal)

newtype Color = Color JSVal
  deriving newtype (ToObject, ToJSVal, FromJSVal)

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

-- | The name of a property that objects of type @o@ have, holding an @a@.
newtype Property o a = Property MisoString

-- | Sets a property: @(opacity .= 0.5) material@.
(.=) :: (ToObject o, ToJSVal a) => Property o a -> a -> o -> IO ()
(Property name .= value) o = setField o name value

-- | Reads a property: @material ^. color@.
(^.) :: (ToObject o, FromJSVal a) => o -> Property o a -> IO a
o ^. Property name = fromJSValUnchecked =<< o ! name

infixr 4 .=, ^.

color :: Property MeshBasicMaterial Color
color = Property "color"

-- | Width and height of the canvas, in CSS pixels.
setSize :: WebGLRenderer -> Int -> Int -> IO ()
setSize renderer width height = void (renderer # "setSize" $ (width, height, True))

render :: WebGLRenderer -> Scene -> PerspectiveCamera -> IO ()
render renderer scene camera = void (renderer # "render" $ (scene, camera))
