{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | The parts of three.js the game uses, with types so that a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three (
  -- * Objects
  Obj (..),
  Object,
  Paint,
  Geometry,
  Texture,
  new,
  newMesh,
  add,
  floats,
  copyOf,
  copyOfObject,
  keep,
  dispose,
  setGrain,

  -- * Each frame
  Pose (..),
  still,
  place,
  setOpacity,
  setSinglePass,
  setCoordinates,
  setVertex,
  render,
) where

import Control.Monad (void)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import Miso.DSL (JSVal, ToArgs, ToJSVal, ToObject, eval, jsg, setField, (!), (#))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)
import Mparkour.Math (Quaternion (..), Vec (..))

-- | A three.js object of a kind.
newtype Obj (kind :: Kind) = Obj JSVal
  deriving newtype (ToObject, ToJSVal)

data Kind = Placed | Painted | Shaped | Pictured

-- | What can be placed in the scene, and the scene.
type Object = Obj Placed

-- | A material.
type Paint = Obj Painted

type Geometry = Obj Shaped

type Texture = Obj Pictured

-- | @new "Mesh" args@ is @new THREE.Mesh(...args)@.
new :: (ToArgs args) => MisoString -> args -> IO (Obj kind)
new name args = Obj <$> (jsg "THREE" ! name >>= (`DSL.new` args))

newMesh :: Geometry -> Paint -> IO Object
newMesh geometry paint = new "Mesh" (geometry, paint)

add :: Object -> Object -> IO ()
add parent child = void (parent # "add" $ [child])

-- | A @Float32Array@ of these numbers, made in one call however many there are.
floats :: [Double] -> IO JSVal
floats xs = withArrayLen xs (flip jsFloats)

-- | A material with the same looks, with properties of its own. They share their defines.
copyOf :: Paint -> IO Paint
copyOf paint = do
  copy <- paint # "clone" $ ()
  setField copy "defines" (paint ! "defines")
  pure (Obj copy)

-- | The same object once more, with the same geometries and materials.
copyOfObject :: Object -> IO Object
copyOfObject o = Obj <$> (o # "clone" $ ())

-- | Marks a geometry or material as used by more than one group.
keep :: Obj kind -> IO ()
keep o = setField o "kept" True

-- | Frees the GPU's memory of everything in a group (three.js doesn't), but not of what
-- there is to 'keep'.
dispose :: Object -> IO ()
dispose o = o `each` "o => [o.geometry, o.material].forEach(x => x?.kept || x?.dispose())"

-- | Turns the noise ("Grain") of an object and everything in it on or off, where there is any.
setGrain :: Object -> Bool -> IO ()
setGrain o on = o `each` ("o => { const m = o.material; if (m?.defines?.GRAIN !== undefined) { m.defines.GRAIN = " <> flag <> "; m.needsUpdate = true; } }")
  where
    flag = if on then "true" else "false"

-- | Runs a JS function on an object and everything in it.
each :: Object -> MisoString -> IO ()
each o function = void (o # "traverse" $ [eval ("(" <> function <> ")")])

-- | Where an object is, seen from what it was added to.
data Pose = Pose {at :: Vec, turn :: Quaternion, size :: Vec}

still :: Pose
still = Pose 0 mempty 1

-- | Shows an object somewhere, or hides it.
place :: Object -> Maybe Pose -> IO ()
place o = \case
  Nothing -> jsHide o
  Just (Pose (V3 x y z) (Quaternion w (V3 i j k)) (V3 a b c)) -> jsPlace o x y z i j k w a b c

-- | Changes the four numbers of one copy of a mesh.
setVertex :: JSVal -> Int -> Vec -> Double -> IO ()
setVertex attribute i (V3 x y z) = jsVertex attribute i x y z

-- Each is one call from wasm to JS. Miso's DSL makes ten or more for the same, too slow for
-- what happens many times a frame.
#ifdef wasm32_HOST_ARCH
foreign import javascript unsafe "$1.visible = false" jsHide :: Object -> IO ()
foreign import javascript unsafe "$1.visible = true; $1.position.set($2, $3, $4); $1.quaternion.set($5, $6, $7, $8); $1.scale.set($9, $10, $11)" jsPlace :: Object -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "$1.setXYZW($2, $3, $4, $5, $6); $1.addUpdateRange(4 * $2, 4); $1.needsUpdate = true" jsVertex :: JSVal -> Int -> Double -> Double -> Double -> Double -> IO ()
foreign import javascript unsafe "new Float32Array(new Float64Array(__exports.memory.buffer, $1, $2))" jsFloats :: Ptr Double -> Int -> IO JSVal
foreign import javascript unsafe "$1.opacity = $2" setOpacity :: Paint -> Double -> IO ()
foreign import javascript unsafe "$1.forceSinglePass = !!$2" setSinglePass :: Paint -> Bool -> IO ()
foreign import javascript unsafe "$1.render($2, $3)" render :: JSVal -> Object -> Object -> IO ()
-- | How often a texture repeats over a unit of its coordinates, and where it starts.
foreign import javascript unsafe "$1.repeat.set($2, $3); $1.offset.set($4, $5)" setCoordinates :: Texture -> Double -> Double -> Double -> Double -> IO ()
#else
-- Native builds are only for the editor and the linters.
jsHide _ = pure ()
jsPlace _ _ _ _ _ _ _ _ _ _ _ = pure ()
jsVertex _ _ _ _ _ _ = pure ()
jsFloats :: Ptr Double -> Int -> IO JSVal
jsFloats _ _ = DSL.toJSVal ()
setOpacity _ _ = pure ()
setSinglePass _ _ = pure ()
render _ _ _ = pure ()
setCoordinates :: Texture -> Double -> Double -> Double -> Double -> IO ()
setCoordinates _ _ _ _ _ = pure ()
#endif
