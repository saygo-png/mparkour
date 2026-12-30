{-# LANGUAGE CPP #-}

-- | The parts of three.js the game uses, with types so that a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three where

import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import Miso.DSL (JSVal, ToArgs, ToJSVal, ToObject, eval, jsg, setField, (!), (#))
import Miso.DSL qualified as DSL
import Miso.String (MisoString)
import Mparkour.Prelude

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

-- | The same once more: an object with the same geometries and materials, or a material without its defines.
copyOf :: Obj kind -> IO (Obj kind)
copyOf o = Obj <$> (o # "clone" $ ())

-- | Marks a geometry or material as used by more than one group.
keep :: Obj kind -> IO ()
keep o = setField o "kept" True

-- | Takes a group out of its scene, and frees the GPU's memory of everything in it (three.js doesn't), but not
-- of what there is to 'keep'.
dispose :: Object -> IO ()
dispose o = void (o # "removeFromParent" $ ()) >> void (o # "traverse" $ [eval ("(o => [o.geometry, o.material].forEach(x => x?.kept || x?.dispose()))" :: MisoString)])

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
{- FOURMOLU_DISABLE -}
#ifdef wasm32_HOST_ARCH
#define JS(code, name, type) foreign import javascript unsafe code name :: type
#else
-- Native builds are only for the editor and the linters.
#define JS(code, name, type) ;name :: type; name = error "This only runs in the browser."
#endif
JS("$1.visible = false", jsHide, Object -> IO ())
JS("$1.visible = true; $1.position.set($2, $3, $4); $1.quaternion.set($5, $6, $7, $8); $1.scale.set($9, $10, $11)", jsPlace, Object -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> IO ())
JS("$1.setXYZW($2, $3, $4, $5, $6); $1.addUpdateRange(4 * $2, 4); $1.needsUpdate = true", jsVertex, JSVal -> Int -> Double -> Double -> Double -> Double -> IO ())
JS("new Float32Array(new Float64Array(__exports.memory.buffer, $1, $2))", jsFloats, Ptr Double -> Int -> IO JSVal)
JS("$1.opacity = $2", setOpacity, Paint -> Double -> IO ())
JS("$1.forceSinglePass = !!$2", setSinglePass, Paint -> Bool -> IO ())
JS("$1.render($2, $3)", render, JSVal -> Object -> Object -> IO ())
-- | How often a texture repeats over a unit of its coordinates, and where it starts.
JS("$1.repeat.set($2, $3); $1.offset.set($4, $5)", setCoordinates, Texture -> Double -> Double -> Double -> Double -> IO ())
