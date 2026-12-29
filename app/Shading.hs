{-# LANGUAGE MultilineStrings #-}

-- | Changes to three.js's shaders, and shading in the colours of the colorscheme.
module Shading (extendChunk, installShades, shades, glslColour) where

import Mparkour.Scheme (Colour, channels)
import Web

-- | Changes one of the shader chunks that three.js puts its shaders together from.
extendChunk :: MisoString -> (MisoString -> MisoString) -> IO ()
extendChunk name f = do
  chunks <- jsg "THREE" ! "ShaderChunk"
  setField chunks name . f . (<> "\n") =<< get chunks name

-- | Call it once, before anything is drawn. It goes before the fog, which every material includes.
installShades :: IO ()
installShades = do
  extendChunk "fog_pars_fragment" (<> "#ifdef SHADES\nconst vec3 shades[ 33 ] = vec3[ 33 ]( SHADES );\n#endif\n")
  extendChunk "fog_fragment" (shadesFragment <>)

-- | A @#define@ for a material: by how bright its light makes it, it shows mixes of two colours of a
-- palette, those that come closest to its own colour. The palette has to go evenly from dark to light,
-- as the hue would change from shade to shade with others.
shades :: [Colour] -> Colour -> Field
shades palette colour = "SHADES" := intercalate ", " [glslVector (closest (map rgb palette) (shadeOf (rgb colour) (level / 32))) | level <- [0 .. 32]]

shadesFragment :: MisoString
shadesFragment =
  """
  #ifdef SHADES
    float shade = 32.0 * min( dot( gl_FragColor.rgb, vec3( 0.3, 0.6, 0.1 ) ), 1.0 );
    int darker = min( int( shade ), 31 );
    gl_FragColor.rgb = mix( shades[ darker ], shades[ darker + 1 ], shade - float( darker ) );
  #endif

  """

-- | A colour in GLSL, in sRGB.
glslColour :: Colour -> String
glslColour = glslVector . rgb

glslVector :: Vec -> String
glslVector v = "vec3" <> show (v.x, v.y, v.z)

rgb :: Colour -> Vec
rgb c = channels c ^/ 255

-- | A colour under the game's cream light, made as bright as given.
shadeOf :: Vec -> Double -> Vec
shadeOf paint light = vmin 1 (light *^ lit ^/ dot lit (V3 0.3 0.6 0.1))
  where
    lit = paint * rgb 0xfbf1c7

-- | The mix of two colours that is closest to the wanted one. Of mixes about as close, the one of more
-- similar colours.
closest :: [Vec] -> Vec -> Vec
closest palette wanted = maybe wanted fst (listToMaybe (sortOn snd [(mixed, miss) | a : bs <- tails palette, b <- a : bs, let (mixed, miss) = mix a (b - a)]))
  where
    mix a d = (mixed, dot off off + 0.1 * t * (1 - t) * dot d d)
      where
        t = if dot d d == 0 then 0 else clamp01 (dot (wanted - a) d / dot d d)
        mixed = a + t *^ d
        off = mixed - wanted
