{-# LANGUAGE CPP #-}

-- | The parts of three.js the game uses, with types so that a mesh can't go where a
-- material belongs. Anything not here goes through miso's JS DSL.
module Three where

import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import Miso.DSL (JSVal, ToArgs (..), ToJSVal (..), ToObject, eval, setField, (#))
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
new name args = toJSVal name >>= \kind -> Obj <$> (jsNew kind =<< toJSVal =<< toArgs args)

-- | One of three.js's own shapes, by its numbers. Three.js takes 1 for true.
shape :: MisoString -> [Double] -> IO Geometry
shape = new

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

-- | Sets what the rain's shader knows: the time, the share of the drops that show, and the eye's speed.
setRain :: Object -> Double -> Double -> Vec -> IO ()
setRain drops time amount (V3 x y z) = jsRain drops time amount x y z

-- | Sends one raindrop to the GPU, in the place of an older one.
setDrop :: JSVal -> Int -> Drop -> IO ()
setDrop buffer i d = jsDrop buffer (dropSize * i) d.hit.x d.hit.y d.hit.z d.hitTime d.facing.x d.facing.y d.facing.z d.wind.x d.wind.z

-- | Where and when a raindrop hits a surface, the way that faces, and the wind it fell with.
data Drop = Drop {hit :: Vec, hitTime :: Double, facing :: Vec, wind :: Vec}

-- | The numbers of a drop.
dropSize :: Int
dropSize = 9

-- Each is one call from wasm to JS. Miso's DSL makes ten or more for the same, too slow for
-- what happens many times a frame.
{- FOURMOLU_DISABLE -}
#ifdef wasm32_HOST_ARCH
#define JS(code, name, type) foreign import javascript unsafe code name :: type
#else
-- Native builds are only for the editor and the linters.
#define JS(code, name, type) ;name :: type; name = error "This only runs in the browser."
#endif
JS("new THREE[$1](...$2)", jsNew, JSVal -> JSVal -> IO JSVal)
JS("new THREE.Mesh($1, $2)", newMesh, Geometry -> Paint -> IO Object)
-- | Adds the second to the first.
JS("$1.add($2)", add, Object -> Object -> IO ())
JS("$1.visible = false", jsHide, Object -> IO ())
JS("$1.visible = true; $1.position.set($2, $3, $4); $1.quaternion.set($5, $6, $7, $8); $1.scale.set($9, $10, $11)", jsPlace, Object -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> IO ())
JS("const a = $1.array; a[$2] = $3; a[$2 + 1] = $4; a[$2 + 2] = $5; a[$2 + 3] = $6; a[$2 + 4] = $7; a[$2 + 5] = $8; a[$2 + 6] = $9; a[$2 + 7] = $10; a[$2 + 8] = $11; $1.addUpdateRange($2, 9); $1.needsUpdate = true", jsDrop, JSVal -> Int -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> IO ())
JS("new Float32Array(new Float64Array(__exports.memory.buffer, $1, $2))", jsFloats, Ptr Double -> Int -> IO JSVal)
JS("const now = $1.material.uniforms; now.time.value = $2; now.amount.value = $3; const v = now.eyeSpeed.value; v[0] = $4; v[1] = $5; v[2] = $6", jsRain, Object -> Double -> Double -> Double -> Double -> Double -> IO ())
-- | For what is drawn with one paint of its own.
JS("$1.material.opacity = $2", setOpacity, Object -> Double -> IO ())
JS("$1.material.color.set($2)", setColour, Object -> Int -> IO ())
JS("$1.material.forceSinglePass = !!$2", setSinglePass, Object -> Bool -> IO ())
JS("$1.material.depthWrite = !!$2", setDepthWrite, Object -> Bool -> IO ())
-- | Paints a group and everything in it with one paint.
JS("$1.traverse((o) => { o.material = $2; })", paintAll, Object -> Paint -> IO ())
-- | What has a higher number is drawn later.
JS("$1.renderOrder = $2", setOrder, Object -> Int -> IO ())
JS("$1.render($2, $3)", render, JSVal -> Object -> Object -> IO ())
-- | Compiles what an object needs to be seen by a camera in a scene, without making the page wait for it. Firefox can't
-- tell when its shaders are done (it has no KHR_parallel_shader_compile), but does its work for WebGL in order, so
-- it is done with them once it is done with what comes after them. Asking for the uniforms has three.js do what it
-- else does when it first draws with a program.
JS("$1.compileAsync($2, $3, $4).then(async () => { const gl = $1.getContext(), programs = [...$1.info.programs], after = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0); gl.flush(); while (gl.getSyncParameter(after, gl.SYNC_STATUS) === gl.UNSIGNALED) await new Promise((later) => setTimeout(later, 4)); gl.deleteSync(after); for (const program of programs) program.getUniforms(); $2.ready = true; })", compile, JSVal -> Object -> Object -> Object -> IO ())
-- | Whether 'compile' is done with it, or web/index.html with the wand.
JS("!!$1.ready", isReady, Object -> IO Bool)
-- | Draws a scene off screen, into a target of this size, and then, once the GPU is done, into the page's canvas of this
-- id, upside down. Not on the game's canvas, as some browsers show what is drawn there right away.
JS("const to = document.getElementById($7); if (to && !to.waiting) { to.waiting = true; to.pixels ||= new ImageData($3, $4); $1.setRenderTarget($2); $1.render($5, $6); $1.setRenderTarget(null); $1.readRenderTargetPixelsAsync($2, 0, 0, $3, $4, to.pixels.data).then(() => { to.getContext('2d').putImageData(to.pixels, 0, 0); to.className = 'drawn'; }).catch(console.error).finally(() => (to.waiting = false)); }", renderTo, JSVal -> JSVal -> Int -> Int -> Object -> Object -> JSVal -> IO ())
