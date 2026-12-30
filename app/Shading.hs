{-# LANGUAGE MultilineStrings #-}

-- | Changes to three.js's shaders, and shading in the colours of the colorscheme.
module Shading (installShaders, shades, glslColour) where

import Mparkour.Scheme (Colour, channels)
import Web

-- | Changes one of the shader chunks that three.js puts its shaders together from.
extendChunk :: MisoString -> (MisoString -> MisoString) -> IO ()
extendChunk name f = do
  chunks <- jsg "THREE" ! "ShaderChunk"
  setField chunks name . f . (<> "\n") =<< get chunks name

-- | Call it once, before anything is drawn. The stars and the shades go before the fog, in the chunk that
-- every material includes.
installShaders :: IO ()
installShaders = do
  extendChunk "map_fragment" (<> only "GRID_LINE" gridFragment <> only "FADES_NEAR" "diffuseColor.a *= smoothstep( 1.0, 8.0, vFogDepth );")
  extendChunk "fog_pars_vertex" (<> only "STARS" "varying float vTwinkle;")
  extendChunk "fog_vertex" (<> only "STARS" "vTwinkle = float( gl_VertexID % 8 );")
  extendChunk "fog_pars_fragment" (<> only "STARS" "varying float vTwinkle;" <> only "SHADES" "const vec3 shades[ 33 ] = vec3[ 33 ]( SHADES );")
  extendChunk "fog_fragment" ((only "STARS" starFragment <> only "SHADES" shadesFragment) <>)

-- | Code for the materials that define something.
only :: MisoString -> MisoString -> MisoString
only name code = "#ifdef " <> name <> "\n" <> code <> "\n#endif\n"

-- | A @#define@ for a material: by how bright its light makes it, it shows mixes of two colours of a
-- palette, those that come closest to its own colour. The palette has to go evenly from dark to light,
-- as the hue would change from shade to shade with others.
shades :: [Colour] -> Colour -> Field
shades palette colour = "SHADES" := intercalate ", " [glslVector (closest (map rgb palette) (shadeOf (rgb colour) (level / 32))) | level <- [0 .. 32]]

shadesFragment :: MisoString
shadesFragment =
  """
  float shade = 32.0 * min( dot( gl_FragColor.rgb, vec3( 0.3, 0.6, 0.1 ) ), 1.0 );
  int darker = min( int( shade ), 31 );
  gl_FragColor.rgb = mix( shades[ darker ], shades[ darker + 1 ], shade - float( darker ) );
  """

-- | The ground grid: a line every 2 m and a stronger one every 10 m.
gridFragment :: MisoString
gridFragment =
  """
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
  """

-- | Stars shimmer in eight groups, each at its own speed. The material's opacity is the time.
starFragment :: MisoString
starFragment =
  """
  gl_FragColor.a = 0.55 + 0.45 * sin( opacity * ( 0.7 + 0.1 * vTwinkle ) + 2.0 * vTwinkle );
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
