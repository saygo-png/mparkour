{-# LANGUAGE MultilineStrings #-}

-- | Changes to three.js's shaders.
module Shading (installShaders, glslColour) where

import Mparkour.Scheme (Colour, channels)
import Web

-- | Changes one of the shader chunks that three.js puts its shaders together from.
extendChunk :: MisoString -> (MisoString -> MisoString) -> IO ()
extendChunk name f = do
  chunks <- jsg "THREE" ! "ShaderChunk"
  setField chunks name . f . (<> "\n") =<< prop chunks name

-- | Call it once, before anything is drawn. The stars go before the fog, in the chunk that
-- every material includes.
installShaders :: IO ()
installShaders = do
  extendChunk "map_fragment" (<> only "GRID_LINE" gridFragment <> only "FADES_NEAR" "diffuseColor.a *= smoothstep( 1.0, 8.0, vFogDepth );")
  extendChunk "fog_pars_vertex" (<> only "STARS" "varying float vTwinkle;")
  extendChunk "fog_vertex" (<> only "STARS" "vTwinkle = float( gl_VertexID % 8 );")
  extendChunk "fog_pars_fragment" (<> only "STARS" "varying float vTwinkle;")
  extendChunk "fog_fragment" (only "STARS" starFragment <>)

-- | Code for the materials that define something.
only :: MisoString -> MisoString -> MisoString
only name code = "#ifdef " <> name <> "\n" <> code <> "\n#endif\n"

-- | The grid: a line every 2 m.
gridFragment :: MisoString
gridFragment =
  """
  // Across and along, in tiles of 2 m, which start with a line.
  vec2 gridAt = vUv * vec2( 1.0, -1.0 );
  const vec2 gridWidth = vec2( 0.03125 );
  // The share of the pixel that is line: the line up to its end minus the line
  // up to its start.
  vec2 gridPixel = max( fwidth( gridAt ), 1e-6 );
  vec2 gridStart = gridAt - 0.5 * gridPixel;
  vec2 gridEnd = gridAt + 0.5 * gridPixel;
  vec2 gridShare = ( ( floor( gridEnd ) - floor( gridStart ) ) * gridWidth
    + min( fract( gridEnd ), gridWidth ) - min( fract( gridStart ), gridWidth ) ) / gridPixel;
  diffuseColor.rgb = mix( diffuseColor.rgb, sRGBTransferEOTF( vec4( GRID_LINE, 1.0 ) ).rgb, max( gridShare.x, gridShare.y ) );
  """

-- | Stars shimmer in eight groups, each at its own speed. The material's opacity is the time.
starFragment :: MisoString
starFragment =
  """
  gl_FragColor.a = 0.55 + 0.45 * sin( opacity * ( 0.7 + 0.1 * vTwinkle ) + 2.0 * vTwinkle );
  """

-- | A colour in GLSL, in sRGB.
glslColour :: Colour -> MisoString
glslColour c = "(vec3" <> show (round r :: Int, round g :: Int, round b :: Int) <> " / 255.0)"
  where
    V3 r g b = channels c
