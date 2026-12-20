{-# LANGUAGE OverloadedStrings #-}

{- | Low-fi sound effects, synthesised with WebAudio, plus one recorded sound.
The game tells this module what happened in the ticks it ran; nothing here
touches the sim.
-}
module Sound (
  Sound (..),
  Audio,
  new,
  resume,
  play,
  setGlide,
) where

import Control.Monad (forM, forM_, when)
import Data.Bits (shiftL, shiftR, xor)
import Data.IORef
import Data.Word (Word32)
import Miso.DSL (JSVal, jsg, setField, toJSVal, (!))
import Miso.String (MisoString)
import Web hiding (new)
import Web qualified

data Sound
  = -- | Hitting the ground, with the speed of the impact (m/s).
    Land Double
  | GaStart
  | -- | Picking up an orb: a crow's caw (web/sounds/crow_caw.wav, CC0 by zeroisnotnull).
    OrbPickup
  | CheckpointReached
  | Death
  deriving stock (Eq, Show)

{- | The sound system. It starts silent: browsers only allow audio after a
user gesture, so the WebAudio graph is made on the first 'resume'.
-}
newtype Audio = Audio (IORef (Maybe Synth))

data Synth = Synth
  { ctx :: JSVal
  , master :: JSVal
  , noise :: JSVal
  -- ^ A second of noise, to play slices of.
  , caw :: IORef (Maybe JSVal)
  -- ^ The orb sound, once it has loaded.
  , glide :: IORef (Maybe Glide)
  -- ^ The Angelic Descent chord, while it plays.
  }

-- | A sound that keeps playing: its volume and its oscillators.
data Glide = Glide JSVal [JSVal]

new :: IO Audio
new = Audio <$> newIORef Nothing

-- | Sets up and starts (or unpauses) audio. Call it from a click.
resume :: Audio -> IO ()
resume (Audio ref) = do
  synth <- readIORef ref
  synth' <- maybe ((Just <$> makeSynth) `orElse` pure Nothing) (pure . Just) synth
  writeIORef ref synth'
  forM_ synth' $ \s -> do
    state <- get s.ctx "state"
    when (state == ("suspended" :: MisoString)) $ forget =<< call s.ctx "resume" ()

makeSynth :: IO Synth
makeSynth = do
  ctx <- Web.new "AudioContext" ()
  master <- gainNode ctx 0.5
  connect master =<< ctx ! "destination"
  noise <- noiseBuffer ctx
  caw <- newIORef Nothing
  -- The caw loads in the background; until then the orb beeps.
  background $ do
    response <- await =<< call (jsg "window") "fetch" ["sounds/crow_caw.wav" :: MisoString]
    ok <- get response "ok"
    when ok $ do
      bytes <- await =<< call response "arrayBuffer" ()
      writeIORef caw . Just =<< await =<< call ctx "decodeAudioData" [bytes]
  Synth ctx master noise caw <$> newIORef Nothing

-- * Sounds

play :: Audio -> Sound -> IO ()
play (Audio ref) sound = readIORef ref >>= mapM_ go
  where
    go s = case sound of
      Land speed -> do
        let k = min 1 (speed / 14)
        tone s "sine" 140 45 0.12 (0.25 + 0.45 * k) 0
        noiseBurst s (0.08 + 0.08 * k) (500 + 1500 * k) (0.15 + 0.35 * k)
      GaStart -> do
        tone s "square" 260 880 0.16 0.12 0
        tone s "triangle" 520 1760 0.2 0.1 0.03
      OrbPickup ->
        readIORef s.caw >>= \case
          Just buf -> do
            src <- call s.ctx "createBufferSource" ()
            setField src "buffer" buf
            g <- gainNode s.ctx 0.8
            connect src g
            connect g s.master
            call_ src "start" ()
          Nothing -> tone s "square" 900 600 0.12 0.1 0
      CheckpointReached ->
        -- C major, arpeggiated.
        forM_ (zip [0 ..] [523, 659, 784, 1047]) $ \(i, f) -> tone s "square" f f 0.12 0.1 (i * 0.07)
      Death -> tone s "sawtooth" 300 60 0.35 0.12 0

{- | The Angelic Descent sound, on while gliding: a soft, warm chord (A3, E4,
A4) that swells gently and breathes.
-}
setGlide :: Audio -> Bool -> IO ()
setGlide (Audio ref) on = readIORef ref >>= mapM_ go
  where
    go s = do
      playing <- readIORef s.glide
      t <- now s
      case playing of
        Nothing | on -> do
          filt <- call s.ctx "createBiquadFilter" ()
          setField filt "type" ("lowpass" :: MisoString)
          setParam filt "frequency" 900
          setParam filt "Q" 0.3
          oscs <- forM (zip [0 ..] [220, 329.6, 440]) $ \(i, hz) -> do
            o <- oscillator s (if i == 0 then "triangle" else "sine")
            setParam o "frequency" hz
            setParam o "detune" ((i - 1) * 4)
            connect o filt
            call_ o "start" [t]
            pure o
          g <- gainNode s.ctx 0
          connect filt g
          connect g s.master
          volume <- g ! "gain"
          call_ volume "linearRampToValueAtTime" (0.06 :: Double, t + 0.35)
          -- Breathing: a slow wobble on the volume.
          lfo <- oscillator s "sine"
          setParam lfo "frequency" 0.8
          depth <- gainNode s.ctx 0.012
          connect lfo depth
          connect depth volume
          call_ lfo "start" [t]
          writeIORef s.glide (Just (Glide g (lfo : oscs)))
        Just (Glide g oscs) | not on -> do
          volume <- g ! "gain"
          current <- get volume "value"
          call_ volume "cancelScheduledValues" [t]
          call_ volume "setValueAtTime" (current :: Double, t)
          call_ volume "linearRampToValueAtTime" (0 :: Double, t + 0.25)
          forM_ oscs $ \o -> call_ o "stop" [t + 0.3]
          writeIORef s.glide Nothing
        _ -> pure ()

-- * Synthesis

now :: Synth -> IO Double
now s = get s.ctx "currentTime"

gainNode :: JSVal -> Double -> IO JSVal
gainNode ctx level = do
  g <- call ctx "createGain" ()
  setParam g "gain" level
  pure g

oscillator :: Synth -> MisoString -> IO JSVal
oscillator s wave = do
  o <- call s.ctx "createOscillator" ()
  setField o "type" wave
  pure o

connect :: JSVal -> JSVal -> IO ()
connect from to = call_ from "connect" [to]

-- | Sets an audio parameter's value now.
setParam :: JSVal -> MisoString -> Double -> IO ()
setParam node name v = do
  p <- node ! name
  setField p "value" v

{- | A quick attack to a peak, then an exponential decay to silence: the
volume shape of every effect.
-}
envelope :: JSVal -> Double -> Double -> Double -> Double -> IO ()
envelope g t attack decay peak = do
  v <- g ! "gain"
  call_ v "setValueAtTime" (0 :: Double, t)
  call_ v "linearRampToValueAtTime" (peak, t + attack)
  call_ v "exponentialRampToValueAtTime" (0.0001 :: Double, t + attack + decay)

-- | A tone sliding from one frequency to another: wave, from, to (Hz), length (s), peak volume, delay (s).
tone :: Synth -> MisoString -> Double -> Double -> Double -> Double -> Double -> IO ()
tone s wave f0 f1 dur peak delay = do
  t <- (+ delay) <$> now s
  o <- oscillator s wave
  freq <- o ! "frequency"
  call_ freq "setValueAtTime" (f0, t)
  call_ freq "exponentialRampToValueAtTime" (f1, t + dur)
  g <- gainNode s.ctx 0
  envelope g t 0.005 dur peak
  connect o g
  connect g s.master
  call_ o "start" [t]
  call_ o "stop" [t + dur + 0.05]

-- | A burst of filtered noise: length (s), low-pass cutoff (Hz), peak volume.
noiseBurst :: Synth -> Double -> Double -> Double -> IO ()
noiseBurst s dur cutoff peak = do
  t <- now s
  src <- call s.ctx "createBufferSource" ()
  setField src "buffer" s.noise
  filt <- call s.ctx "createBiquadFilter" ()
  setField filt "type" ("lowpass" :: MisoString)
  setParam filt "frequency" cutoff
  g <- gainNode s.ctx 0
  envelope g t 0.003 dur peak
  connect src filt
  connect filt g
  connect g s.master
  -- A different slice of the noise each time.
  let offset = 0.8 * (t * 7.3 - fromIntegral (floor (t * 7.3) :: Int))
  call_ src "start" (t, offset, dur)

{- | One second of sample-and-hold noise: a new random value every sixth
sample, for a crunchy, low-fi texture.
-}
noiseBuffer :: JSVal -> IO JSVal
noiseBuffer ctx = do
  rate <- get ctx "sampleRate"
  let n = round (rate :: Double) :: Int
      held = take n (concatMap (replicate 6) (randoms 0x9e3779b9))
  buf <- call ctx "createBuffer" (1 :: Int, n, rate)
  samples <- Web.new "Float32Array" . (: []) =<< toJSVal held
  call_ buf "copyToChannel" (samples, 0 :: Int)
  pure buf

-- | Uniform values in [-1, 1) from a xorshift generator.
randoms :: Word32 -> [Double]
randoms = map (\x -> fromIntegral x / 2147483648 - 1) . drop 1 . iterate step
  where
    step = (\x -> x `xor` shiftL x 5) . (\x -> x `xor` shiftR x 17) . (\x -> x `xor` shiftL x 13)
