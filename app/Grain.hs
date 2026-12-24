{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shading made of noise that lies on the surfaces, after runevision's
-- Surface-Stable Fractal Dithering (https://runevision.com/tech/dither3d/), with
-- simplex noise instead of dots. A surface shows only colours of the colorscheme: where its
-- lit, fogged colour falls between two of them, the noise picks one.
--
-- The noise is fixed to the object, so it moves with it on the screen. Its grains
-- come in sizes that are powers of two, chosen by distance to stay about the same
-- size on the screen. As you come closer, each size fades into the next smaller one.
module Grain (
  installGrain,
  grained,
  grainedSprite,
  scattering,
  shaded,
  shadedAlong,
  twinkle,
  setGrain,
  extendChunk,
  glslColour,
) where

import Control.Monad (unless)
import Data.Bits (shiftR, (.&.))
import Data.List (intercalate, sortOn, tails)
import Data.Maybe (fromMaybe, listToMaybe)
import Miso.DSL (JSVal, isUndefined, jsg, setField, (!))
import Miso.String (MisoString)
import Mparkour.Math
import Three qualified
import Web

-- | Turns the noise of a material on or off. Without it, 'shadedAlong' materials
-- blend the same palette colours smoothly, and three.js draws the others as usual.
-- Does nothing to materials that never had it.
setGrain :: Bool -> JSVal -> IO ()
setGrain on material = do
  defines <- material ! "defines"
  none <- isUndefined defines
  unless none $ do
    setField defines "GRAIN" on -- Three.js leaves out a define that is false.
    setField material "needsUpdate" True

-- | Adds the noise to three.js's fog shader chunks, which every material includes.
-- Only 'grained' materials use it. Call it once, before anything is drawn.
installGrain :: IO ()
installGrain = do
  extendChunk "fog_pars_vertex" (<> vertexInputs)
  extendChunk "fog_vertex" (<> vertexMain)
  extendChunk "fog_pars_fragment" (<> fragmentFunctions)
  extendChunk "fog_fragment" (\fog -> "#ifdef GRAIN\n" <> fragmentMain <> "\n#else\n" <> smoothMain <> fog <> "\n#endif\n")

-- | Changes one of the shader chunks that three.js puts its shaders together from.
extendChunk :: MisoString -> (MisoString -> MisoString) -> IO ()
extendChunk name f = do
  chunks <- jsg "THREE" ! "ShaderChunk"
  setField chunks name . f . (<> "\n") =<< get chunks name

-- | Draws a material with the noise: its opacity and the fog become noise.
grained :: (Three.Material m) => m -> IO m
grained = define []

-- | 'grained', for the material of a sprite. Its grain shimmers with 'twinkle'.
grainedSprite :: (Three.Material m) => m -> IO m
grainedSprite = define ["GRAIN_SPRITE" := True]

-- | 'grained', for a mesh that is scaled up to scatter: its grains fly apart with it.
-- Scale it evenly.
scattering :: (Three.Material m) => m -> IO m
scattering = define ["GRAIN_SCATTERS" := True]

-- | The depth to scale a 'grainedSprite' by, at a time in seconds, for its grain to
-- shimmer. Three.js ignores a sprite's depth, so it can carry the time to the
-- shader: from 1 to 2 over 64 seconds, then again.
twinkle :: Double -> Double
twinkle seconds = 1 + turns - fromIntegral (floor turns :: Int)
  where
    turns = seconds / 64

-- | Also draws its light and shade as noise: mixes of two colours of a palette
-- that come closest to the material's own colour at every brightness.
shaded :: (Three.Material m) => [Int] -> Int -> m -> IO m
shaded = shadedWith []

-- | 'shaded', with a palette that goes evenly from dark to light. With the noise off,
-- its colours blend smoothly; other palettes would change hue from shade to shade.
shadedAlong :: (Three.Material m) => [Int] -> Int -> m -> IO m
shadedAlong = shadedWith ["GRAIN_RAMP" := True]

shadedWith :: (Three.Material m) => [Field] -> [Int] -> Int -> m -> IO m
shadedWith fields palette colour =
  define $
    [ "GRAIN_LEVELS" := length mixes
    , "GRAIN_FIRST" := vectors [first | (first, _, _) <- mixes]
    , "GRAIN_SECOND" := vectors [second | (_, second, _) <- mixes]
    , "GRAIN_SHARE" := commas [show share | (_, _, share) <- mixes]
    ]
      ++ fields
  where
    mixes = [mix (map rgb palette) (shadeOf (rgb colour) (level / 32)) | level <- [0 .. 32]]
    vectors = commas . map glslVector
    commas = intercalate ", "

-- | A colour in GLSL, in sRGB.
glslColour :: Int -> String
glslColour = glslVector . rgb

glslVector :: Vec -> String
glslVector (V3 x y z) = "vec3(" <> intercalate ", " (map show [x, y, z]) <> ")"

rgb :: Int -> Vec
rgb c = V3 (channel 16) (channel 8) (channel 0)
  where
    channel s = fromIntegral (c `shiftR` s .&. 255) / 255

-- | A colour under the game's cream light, made as bright as given.
shadeOf :: Vec -> Double -> Vec
shadeOf (V3 r g b) light = V3 (scale lit.x) (scale lit.y) (scale lit.z)
  where
    V3 lr lg lb = rgb 0xfbf1c7
    lit = V3 (r * lr) (g * lg) (b * lb)
    scale x = min 1 (x * light / dot lit (V3 0.3 0.6 0.1))

-- | The two colours that mix closest to the wanted one, and the share of the second.
-- Of mixes about as close, the one of more similar colours, for a calmer noise.
mix :: [Vec] -> Vec -> (Vec, Vec, Double)
mix palette wanted = fromMaybe (wanted, wanted, 0) (listToMaybe (sortOn miss [(a, b, share a b) | a : bs <- tails palette, b <- a : bs]))
  where
    share a b = let d = b - a in if dot d d == 0 then 0 else max 0 (min 1 (dot (wanted - a) d / dot d d))
    miss (a, b, t) = let off = a + t *^ (b - a) - wanted in dot off off + 0.1 * t * (1 - t) * dot (b - a) (b - a)

-- | Turns the noise on in a material's shaders, with more @#define@s.
define :: (Three.Material m) => [Field] -> m -> IO m
define fields m = do
  setField m "defines" =<< object (("GRAIN" := True) : fields)
  pure m

vertexInputs :: MisoString
vertexInputs =
  """
  varying vec3 vGrainAt;
  varying vec3 vGrainNormal;
  varying vec3 vGrainEye;
  varying float vGrainAngle;
  varying float vGrainTime;
  """

vertexMain :: MisoString
vertexMain =
  """
  // All along the object's own axes, so the grain sticks to moving objects, but
  // in metres, so that scaling an object doesn't stretch it.
  mat3 grainAxes = mat3( modelViewMatrix );
  vec3 grainScale = vec3( length( grainAxes[ 0 ] ), length( grainAxes[ 1 ] ), length( grainAxes[ 2 ] ) );
  vGrainAt = position * grainScale;
  #ifdef GRAIN_SPRITE
    // It always faces the eye.
    vGrainNormal = vec3( 0.0, 0.0, 1.0 );
    vGrainEye = vec3( 0.0, 0.0, length( modelViewMatrix[ 3 ].xyz ) );
    // From 0 to 1 ('twinkle').
    vGrainTime = length( modelMatrix[ 2 ].xyz ) - 1.0;
  #else
    vGrainNormal = normal / grainScale;
    vGrainEye = - modelViewMatrix[ 3 ].xyz * grainAxes / grainScale;
  #endif
  #ifdef GRAIN_SCATTERS
    // Back to the size the mesh was made in, where its grains stay in place.
    vGrainAt = position;
    vGrainEye /= grainScale;
  #endif
  // The angle a grain covers: there are 750 in the height of the screen.
  vGrainAngle = 2.0 / ( projectionMatrix[ 1 ][ 1 ] * 750.0 );
  """

fragmentFunctions :: MisoString
fragmentFunctions =
  """
  #ifdef GRAIN_LEVELS
  const vec3 grainFirst[ GRAIN_LEVELS ] = vec3[ GRAIN_LEVELS ]( GRAIN_FIRST );
  const vec3 grainSecond[ GRAIN_LEVELS ] = vec3[ GRAIN_LEVELS ]( GRAIN_SECOND );
  const float grainShare[ GRAIN_LEVELS ] = float[ GRAIN_LEVELS ]( GRAIN_SHARE );
  #endif

  #ifdef GRAIN
  varying vec3 vGrainAt;
  varying vec3 vGrainNormal;
  varying vec3 vGrainEye;
  varying float vGrainAngle;
  varying float vGrainTime;

  // Three random numbers from 0 to 1 (pcg3d, Jarzynski and Olano 2020).
  vec3 grainRandom( ivec2 cell, ivec2 level, int salt ) {
    uvec3 v = uvec3( cell, ( level.x + 64 ) * 1024 + ( level.y + 64 ) * 4 + salt );
    v = v * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return vec3( v >> 8u ) / 16777216.0;
  }

  // What one corner of a triangle of the simplex grid adds to three noises.
  vec3 grainCorner( vec2 fromCorner, ivec2 corner, ivec2 level, int side ) {
    vec3 random = grainRandom( corner, level, side );
    #ifdef GRAIN_SPRITE
      // Shimmer: the slopes turn, each at its own speed. They make a whole
      // number of turns, one or two a second, before the time starts again.
      random += vGrainTime * floor( 64.0 + 64.0 * random.yzx );
    #endif
    // The slopes point along a diamond, which is cheaper than a circle.
    vec3 slopeX = abs( fract( random ) * 4.0 - 2.0 ) - 1.0;
    vec3 slopeY = abs( fract( random + 0.25 ) * 4.0 - 2.0 ) - 1.0;
    float near = max( 0.5 - dot( fromCorner, fromCorner ), 0.0 );
    near *= near;
    return near * near * ( fromCorner.x * slopeX + fromCorner.y * slopeY );
  }

  // Three simplex noises around 0, with grains of the size of this level.
  vec3 grainOctave( vec2 at, ivec2 level, int side ) {
    // 0.4 makes a grain about as wide as its size.
    vec2 p = 0.4 * at / exp2( vec2( level ) );
    vec2 corner = floor( p + ( p.x + p.y ) * 0.36602540 );
    vec2 a = p - corner + ( corner.x + corner.y ) * 0.21132487;
    vec2 next = a.x > a.y ? vec2( 1.0, 0.0 ) : vec2( 0.0, 1.0 );
    return grainCorner( a, ivec2( corner ), level, side )
      + grainCorner( a - next + 0.21132487, ivec2( corner + next ), level, side )
      + grainCorner( a - 0.57735027, ivec2( corner ) + 1, level, side );
  }

  // Three noises at this pixel, spread evenly from 0 to 1.
  vec3 grainNoise() {
    // Flatten the surface along the axis it faces most. The factors settle ties.
    vec3 n = abs( vGrainNormal ) * vec3( 1.0, 1.02, 1.01 );
    int side = n.y >= n.x && n.y >= n.z ? 1 : n.x >= n.z ? 0 : 2;
    vec3 toEye = vGrainEye - vGrainAt;
    vec2 at = side == 1 ? vGrainAt.xz : side == 0 ? vGrainAt.zy : vGrainAt.xy;
    vec2 along = side == 1 ? toEye.xz : side == 0 ? toEye.zy : toEye.xy;

    // The size a grain needs here. A surface seen at a low angle is squashed on
    // the screen, so its grains are longer in that direction, up to a limit.
    // This depends on where the eye is but not on where it looks, so turning
    // the camera never changes the grain.
    float away = length( toEye );
    float facing = abs( dot( normalize( vGrainNormal ), toEye ) ) / away;
    float stretch = min( 1.0 / max( facing, 0.01 ), 4.0 );
    vec2 direction = along / max( length( along ), 1e-6 );
    vec2 size = away * vGrainAngle * sqrt( 1.0 + direction * direction * ( stretch * stretch - 1.0 ) );

    // Between two powers of two, blend the sizes around it. Three of the four
    // are enough: both small, the one closer to big made big, both big.
    vec2 level = log2( size );
    ivec2 small = ivec2( floor( level ) );
    vec2 big = fract( level );
    ivec2 middle = big.x > big.y ? ivec2( 1, 0 ) : ivec2( 0, 1 );
    float most = max( big.x, big.y );
    float least = min( big.x, big.y );
    vec3 share = vec3( 1.0 - most, most - least, least );
    vec3 noise = share.x * grainOctave( at, small, side )
      + share.y * grainOctave( at, small + middle, side )
      + share.z * grainOctave( at, small + 1, side );

    // The noise bunches up around 0. This curve spreads it evenly, so that a
    // share of the grain below a number is that share of the surface. It stays
    // below 1, or it would make holes in opaque things.
    return 0.9999 * smoothstep( -0.0098, 0.0098, noise / length( share ) );
  }

  #ifdef GRAIN_LEVELS
  // One of the two colours that mix to the material's colour at this brightness.
  vec3 grainShade( vec3 wanted, vec2 random ) {
    float light = dot( wanted, vec3( 0.3, 0.6, 0.1 ) ) * float( GRAIN_LEVELS - 1 );
    int level = clamp( int( light + random.y ), 0, GRAIN_LEVELS - 1 );
    return random.x < grainShare[ level ] ? grainSecond[ level ] : grainFirst[ level ];
  }
  #endif
  #endif

  #if defined( GRAIN_RAMP ) && ! defined( GRAIN )
  // What the noise's colours look like from afar: the two mixed evenly.
  vec3 grainMix( int level ) {
    return mix( grainFirst[ level ], grainSecond[ level ], grainShare[ level ] );
  }

  vec3 grainSmooth( vec3 wanted ) {
    float light = min( dot( wanted, vec3( 0.3, 0.6, 0.1 ) ), 1.0 ) * float( GRAIN_LEVELS - 1 );
    int level = min( int( light ), GRAIN_LEVELS - 2 );
    return mix( grainMix( level ), grainMix( level + 1 ), light - float( level ) );
  }
  #endif
  """

fragmentMain :: MisoString
fragmentMain =
  """
  vec3 grain = grainNoise();
  #ifdef GRAIN_LEVELS
    // Shaded materials are opaque, so grain.y is free. They never discard:
    // a shader that can discard makes the GPU shade every fragment before
    // the depth test, even those hidden behind nearer walls.
    gl_FragColor.rgb = grainShade( gl_FragColor.rgb, grain.xy );
  #else
    if ( grain.y >= gl_FragColor.a ) discard;
  #endif
  gl_FragColor.a = 1.0;
  if ( grain.z < smoothstep( fogNear, fogFar, vFogDepth ) ) gl_FragColor.rgb = fogColor;
  """

-- | Used instead of 'fragmentMain' when the noise is off, before three.js's own fog.
smoothMain :: MisoString
smoothMain =
  """
  #ifdef GRAIN_RAMP
    gl_FragColor.rgb = grainSmooth( gl_FragColor.rgb );
  #endif

  """
