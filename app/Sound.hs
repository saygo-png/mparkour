{-# LANGUAGE OverloadedStrings #-}

-- | Low-fi WebAudio sound effects, plus three recorded sounds.
module Sound (
  Sound (..),
  Audio,
  new,
  resume,
  play,
  setGlide,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Miso.DSL (JSVal, jsg, setField, toJSVal, (!))
import Miso.String (MisoString)
import System.Random (mkStdGen, randomRIO, randomRs)
import Web hiding (new)
import Web qualified

data Sound
  = -- | Hitting the ground, with the impact speed (m/s).
    Land Double
  | -- | A step on the ground, with its volume (web/sounds/footsteps.wav, CC BY 4.0 by newagesoup).
    Footstep Double
  | GaStart
  | -- | Picking up an orb: a crow's caw (web/sounds/crow_caw.wav, CC0 by zeroisnotnull).
    OrbPickup
  | CheckpointReached
  | -- | Reaching the last checkpoint: a choir (web/sounds/lun.mp3, CC BY-NC 3.0 by HuntersCrossbow).
    CourseFinished
  | Death
  deriving stock (Eq, Show)

-- | The sound system. Silent until the first 'resume' (browsers need a user gesture).
newtype Audio = Audio (IORef (Maybe Synth))

data Synth = Synth
  { ctx :: JSVal
  , master :: JSVal
  , noise :: JSVal
  , caw :: IORef (Maybe JSVal)
  -- ^ The orb sound, once loaded.
  , steps :: IORef (Maybe JSVal)
  -- ^ The footsteps, once loaded: 'stepCount' of them, 'stepLength' seconds each.
  , choir :: IORef (Maybe JSVal)
  -- ^ The finish sound, once loaded.
  , glide :: IORef (Maybe Glide)
  }

data Glide = Glide JSVal [JSVal]

new :: IO Audio
new = Audio <$> newIORef Nothing

-- | Starts or unpauses audio; call it from a click.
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
  caw <- loadSample ctx "sounds/crow_caw.wav"
  steps <- loadSample ctx "sounds/footsteps.wav"
  choir <- loadSample ctx "sounds/lun.mp3"
  Synth ctx master noise caw steps choir <$> newIORef Nothing

-- | Loads a sound file in the background; empty until it has loaded.
loadSample :: JSVal -> MisoString -> IO (IORef (Maybe JSVal))
loadSample ctx url = do
  sample <- newIORef Nothing
  background $ do
    response <- await =<< call (jsg "window") "fetch" [url]
    ok <- get response "ok"
    when ok $ do
      bytes <- await =<< call response "arrayBuffer" ()
      -- `await` is lazy: without `evaluate`, playing a sound too early would wait for it, and stop the game.
      writeIORef sample . Just =<< evaluate =<< await =<< call ctx "decodeAudioData" [bytes]
  pure sample

stepCount :: Int
stepCount = 5

stepLength :: Double
stepLength = 0.4

-- * Sounds

play :: Audio -> Sound -> IO ()
play (Audio ref) sound = readIORef ref >>= mapM_ go
  where
    go s = case sound of
      Land speed -> do
        let k = min 1 (speed / 14)
        tone s "sine" 140 45 0.12 (0.25 + 0.45 * k) 0
        noiseBurst s (0.08 + 0.08 * k) (500 + 1500 * k) (0.15 + 0.35 * k)
      Footstep volume -> do
        steps <- readIORef s.steps
        forM_ steps $ \buf -> do
          -- A random step at a random pitch, so that walking doesn't sound like a loop.
          i <- randomRIO (0, stepCount - 1)
          src <- sampleSource s buf volume
          setParam src "playbackRate" =<< randomRIO (0.9, 1.1)
          call_ src "start" (0 :: Double, fromIntegral i * stepLength, stepLength)
      GaStart -> do
        tone s "square" 260 880 0.16 0.12 0
        tone s "triangle" 520 1760 0.2 0.1 0.03
      OrbPickup ->
        readIORef s.caw >>= \case
          Just buf -> do
            src <- sampleSource s buf 0.8
            call_ src "start" ()
          -- Until the caw loads, the orb beeps.
          Nothing -> tone s "square" 900 600 0.12 0.1 0
      CheckpointReached -> checkpointChime s
      CourseFinished ->
        readIORef s.choir >>= \case
          Just buf -> do
            src <- sampleSource s buf 0.4
            call_ src "start" ()
          -- Until the choir loads, the finish sounds like any checkpoint.
          Nothing -> checkpointChime s
      Death -> tone s "sawtooth" 300 60 0.35 0.12 0

checkpointChime :: Synth -> IO ()
checkpointChime s =
  forM_ (zip [0 ..] [523, 659, 784, 1047]) $ \(i, f) -> tone s "square" f f 0.12 0.1 (i * 0.07)

-- | The glide sound: a soft A chord that swells and breathes.
setGlide :: Audio -> Bool -> IO ()
setGlide (Audio ref) on = readIORef ref >>= mapM_ go
  where
    go s = do
      playing <- readIORef s.glide
      t <- now s
      case playing of
        Nothing -> when on $ do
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
          lfo <- oscillator s "sine"
          setParam lfo "frequency" 0.8
          depth <- gainNode s.ctx 0.012
          connect lfo depth
          connect depth volume
          call_ lfo "start" [t]
          writeIORef s.glide (Just (Glide g (lfo : oscs)))
        Just (Glide g oscs) -> unless on $ do
          volume <- g ! "gain"
          current <- get volume "value"
          call_ volume "cancelScheduledValues" [t]
          call_ volume "setValueAtTime" (current :: Double, t)
          call_ volume "linearRampToValueAtTime" (0 :: Double, t + 0.25)
          forM_ oscs $ \o -> call_ o "stop" [t + 0.3]
          writeIORef s.glide Nothing

-- * Synthesis

now :: Synth -> IO Double
now s = get s.ctx "currentTime"

gainNode :: JSVal -> Double -> IO JSVal
gainNode ctx level = do
  g <- call ctx "createGain" ()
  setParam g "gain" level
  pure g

-- | A source that plays a loaded sound at a volume, once started.
sampleSource :: Synth -> JSVal -> Double -> IO JSVal
sampleSource s buf volume = do
  src <- call s.ctx "createBufferSource" ()
  setField src "buffer" buf
  g <- gainNode s.ctx volume
  connect src g
  connect g s.master
  pure src

oscillator :: Synth -> MisoString -> IO JSVal
oscillator s wave = do
  o <- call s.ctx "createOscillator" ()
  setField o "type" wave
  pure o

connect :: JSVal -> JSVal -> IO ()
connect from to = call_ from "connect" [to]

setParam :: JSVal -> MisoString -> Double -> IO ()
setParam node name v = do
  p <- node ! name
  setField p "value" v

-- | Quick attack to a peak, then exponential decay: the shape of every effect.
envelope :: JSVal -> Double -> Double -> Double -> Double -> IO ()
envelope g t attack decay peak = do
  v <- g ! "gain"
  call_ v "setValueAtTime" (0 :: Double, t)
  call_ v "linearRampToValueAtTime" (peak, t + attack)
  call_ v "exponentialRampToValueAtTime" (0.0001 :: Double, t + attack + decay)

-- | A sliding tone: wave, from, to (Hz), length (s), peak volume, delay (s).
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

-- | Filtered noise: length (s), low-pass cutoff (Hz), peak volume.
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
  let offset = 0.8 * (t * 7.3 - fromIntegral (floor (t * 7.3) :: Int))
  call_ src "start" (t, offset, dur)

-- | One second of crunchy sample-and-hold noise.
noiseBuffer :: JSVal -> IO JSVal
noiseBuffer ctx = do
  rate <- get ctx "sampleRate"
  let n = round (rate :: Double) :: Int
      held = take n (concatMap (replicate 6) (randomRs (-1, 1 :: Double) (mkStdGen 1)))
  buf <- call ctx "createBuffer" (1 :: Int, n, rate)
  samples <- Web.new "Float32Array" . (: []) =<< toJSVal held
  call_ buf "copyToChannel" (samples, 0 :: Int)
  pure buf
