{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Low-fi WebAudio sound effects, plus recorded ones.
module Sound (
  Sound (..),
  Audio,
  new,
  resume,
  play,
  setGa,
  setGlide,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, guard, unless, when)
import Data.Fixed (mod')
import Data.IORef
import Data.Maybe (isNothing)
import Miso.DSL (JSVal, jsg, setField, toJSVal, (!))
import Miso.String (MisoString)
import Mparkour.Config (chargeRate)
import System.Random (mkStdGen, randomRIO, randomRs)
import Web hiding (new)
import Web qualified

data Sound
  = -- | Hitting the ground, with the impact speed (m/s).
    Land Double
  | -- | A step on the ground, with its volume (web/sounds/footsteps.wav, CC BY 4.0 by newagesoup).
    Footstep Double
  | -- | A slingshot or superjump, with its charge (web/sounds/launch.wav, and
    -- launch_full.wav for a full bar, CC BY-NC 4.0 by GregorQuendel).
    Launch Double
  | -- | A landing jump: one note of the GA sound's recording (web/sounds/bhop.wav,
    -- CC BY-NC 4.0 by GregorQuendel).
    Bhop
  | -- | Picking up an orb: a crow's caw (web/sounds/crow_caw.wav, CC0 by zeroisnotnull).
    OrbPickup
  | -- | The choir backwards, let go as a singing bowl (web/sounds/checkpoint.mp3,
    -- CC BY-NC 4.0 by GregorQuendel; the bowl is synthesized).
    CheckpointReached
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
  , checkpoint :: IORef (Maybe JSVal)
  , gaSample :: IORef (Maybe JSVal)
  , launch :: IORef (Maybe JSVal)
  , launchFull :: IORef (Maybe JSVal)
  , bhop :: IORef (Maybe JSVal)
  -- ^ The GA sound, once loaded.
  , glideLoop :: IORef (Maybe JSVal)
  -- ^ The glide sound, once loaded.
  , flight :: IORef (Maybe Flight)
  , glideAt :: IORef Double
  -- ^ How far into its loop the glide sound was when it last stopped (s).
  , glide :: IORef (Maybe Glide)
  }

-- | The GA sound that is playing.
data Flight = Flight
  { volume :: JSVal
  , source :: JSVal
  , charge :: Double
  -- ^ The bar's charge at the last frame.
  }

-- | The glide sound that is playing.
data Glide = Glide
  { volume :: JSVal
  , source :: JSVal
  , began :: Double
  -- ^ When the loop would have started, to be where it is now.
  , silentAt :: Maybe Double
  -- ^ When it has faded out, if it is fading out.
  }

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
  checkpoint <- loadSample ctx "sounds/checkpoint.mp3"
  gaSample <- loadSample ctx "sounds/ga.wav"
  launch <- loadSample ctx "sounds/launch.wav"
  launchFull <- loadSample ctx "sounds/launch_full.wav"
  bhop <- loadSample ctx "sounds/bhop.wav"
  glideLoop <- loadSample ctx "sounds/glide.mp3"
  Synth ctx master noise caw steps choir checkpoint gaSample launch launchFull bhop glideLoop <$> newIORef Nothing <*> newIORef 0 <*> newIORef Nothing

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
          src <- sampleSource s buf =<< gainNode s.ctx volume
          setParam src "playbackRate" =<< randomRIO (0.9, 1.1)
          call_ src "start" (0 :: Double, fromIntegral i * stepLength, stepLength)
      Launch charge -> do
        t <- now s
        playing <- readIORef s.flight
        forM_ playing $ \f -> endFlight t f 1.26 0.3
        writeIORef s.flight Nothing
        if charge >= 1
          then playSample s s.launchFull 0.55 (pure ())
          else playSample s s.launch (0.35 + 0.35 * charge) (pure ())
      Bhop -> playSample s s.bhop 0.6 (pure ())
      -- Until the caw loads, the orb beeps.
      OrbPickup -> playSample s s.caw 0.8 (tone s "square" 900 600 0.12 0.1 0)
      CheckpointReached -> playSample s s.checkpoint 0.8 (pure ())
      CourseFinished -> playSample s s.choir 0.4 (pure ())
      Death -> tone s "sawtooth" 300 60 0.35 0.12 0

-- | The GA sound, for the bar's charge while GA is active: a choir that swells as
-- the bar fills, then blooms into a steady chord (web/sounds/ga.wav, CC BY-NC 4.0
-- by GregorQuendel). When GA ends it sinks away, but 'Launch' ends it upwards.
-- Call it every frame, after 'play'.
setGa :: Audio -> Maybe Double -> IO ()
setGa (Audio ref) active = readIORef ref >>= mapM_ go
  where
    go s = do
      t <- now s
      playing <- readIORef s.flight
      let same = do
            f <- playing
            charge <- active
            -- A lower charge is another GA.
            guard (charge >= f.charge)
            pure f{charge}
      when (isNothing same) $ forM_ playing $ \f -> endFlight t f 0.79 gaFadeOut
      writeIORef s.flight =<< case same of
        Just f -> pure (Just f)
        Nothing -> maybe (pure Nothing) (start s t) active
    start s t charge = do
      loaded <- readIORef s.gaSample
      forM loaded $ \buf -> do
        g <- gainNode s.ctx 0
        source <- sampleSource s buf g
        setField source "loop" True
        setField source "loopStart" gaLoopStart
        setField source "loopEnd" (gaLoopStart + gaLoopLength)
        setParam source "playbackRate" gaFillRate
        call_ source "start" (t, charge * gaFillLength)
        volume <- g ! "gain"
        fade volume t loudness 0.01
        -- Scheduled now, so that nothing can leave it droning: not an endless
        -- GA, and not a game that stopped updating.
        call_ volume "setValueAtTime" (loudness, t + gaSoundLimit - gaFadeOut)
        call_ volume "linearRampToValueAtTime" (0 :: Double, t + gaSoundLimit)
        call_ source "stop" [t + gaSoundLimit]
        pure Flight{volume, source, charge}
    loudness = 0.55 :: Double

-- | Ends the GA sound: it drops at once and then trails off for some seconds,
-- bending its pitch to a multiple of what it was.
endFlight :: Double -> Flight -> Double -> Double -> IO ()
endFlight t f bend seconds = do
  level <- get f.volume "value"
  call_ f.volume "cancelScheduledValues" [t]
  call_ f.volume "setValueAtTime" (level :: Double, t)
  call_ f.volume "setTargetAtTime" (0 :: Double, t, seconds / 5)
  rate <- f.source ! "playbackRate"
  call_ rate "setValueAtTime" (gaFillRate, t)
  call_ rate "linearRampToValueAtTime" (gaFillRate * bend, t + seconds)
  call_ f.source "stop" [t + seconds]

-- | How long the GA sound trails off when GA ends without a launch, in seconds.
gaFadeOut :: Double
gaFadeOut = 0.7

-- | The parts of ga.wav, in seconds: the swell for the filling bar, then the
-- chord that marks it as full, which settles into a hold that loops. The file
-- goes on for 0.1 s of the loop after that, like 'glideLoopStart'.
gaFillLength, gaLoopStart, gaLoopLength :: Double
gaFillLength = 1.2
gaLoopStart = 2
gaLoopLength = 1.6

-- | Plays ga.wav so that the swell ends just when the bar is full.
gaFillRate :: Double
gaFillRate = gaFillLength * chargeRate

-- | The longest the GA sound plays for one GA, in seconds. The longest flights
-- take about 2.
gaSoundLimit :: Double
gaSoundLimit = 5

-- | The glide sound: a choir that loops for as long as the glide lasts, fading
-- in and out (web/sounds/glide.mp3, CC0 by Blacksmith52). The next glide goes on
-- from where the last one faded out, or swells back up if it is still fading.
-- Call it every frame: it also stops the sound once that has faded out.
setGlide :: Audio -> Bool -> IO ()
setGlide (Audio ref) on = readIORef ref >>= mapM_ go
  where
    go s = do
      t <- now s
      playing <- readIORef s.glide
      case playing of
        Nothing -> when on $ do
          loaded <- readIORef s.glideLoop
          forM_ loaded $ \buf -> do
            at <- readIORef s.glideAt
            g <- gainNode s.ctx 0
            source <- sampleSource s buf g
            setField source "loop" True
            setField source "loopStart" glideLoopStart
            setField source "loopEnd" (glideLoopStart + glideLoopLength)
            call_ source "start" (t, glideLoopStart + at)
            volume <- g ! "gain"
            fade volume t 1.5 0.35
            writeIORef s.glide (Just Glide{volume, source, began = t - at, silentAt = Nothing})
        Just g -> case g.silentAt of
          Nothing -> unless on $ do
            fade g.volume t 0 fadeOut
            writeIORef s.glide (Just g{silentAt = Just (t + fadeOut)})
          Just end
            | t >= end -> do
                call_ g.source "stop" ()
                writeIORef s.glideAt ((end - g.began) `mod'` glideLoopLength)
                writeIORef s.glide Nothing
            | on -> do
                fade g.volume t 1.5 0.35
                writeIORef s.glide (Just g{silentAt = Nothing})
            | otherwise -> pure ()
    fadeOut = 0.6

-- | The part of glide.mp3 that repeats, in seconds. The file goes on for 0.1 s of
-- the loop on both sides, so that decoding and resampling, which blur a file's
-- ends, can't make the seam click.
glideLoopStart, glideLoopLength :: Double
glideLoopStart = 0.1
glideLoopLength = 271950 / 44100

-- * Synthesis

now :: Synth -> IO Double
now s = get s.ctx "currentTime"

gainNode :: JSVal -> Double -> IO JSVal
gainNode ctx level = do
  g <- call ctx "createGain" ()
  setParam g "gain" level
  pure g

-- | Plays a sample at a volume, or does something else if it hasn't loaded yet.
playSample :: Synth -> IORef (Maybe JSVal) -> Double -> IO () -> IO ()
playSample s sample volume notLoaded =
  readIORef sample >>= \case
    Just buf -> do
      src <- sampleSource s buf =<< gainNode s.ctx volume
      call_ src "start" ()
    Nothing -> notLoaded

-- | A source that plays a loaded sound through a volume node, once started.
sampleSource :: Synth -> JSVal -> JSVal -> IO JSVal
sampleSource s buf g = do
  src <- call s.ctx "createBufferSource" ()
  setField src "buffer" buf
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

-- | Moves a volume from what it is now to another, in some seconds.
fade :: JSVal -> Double -> Double -> Double -> IO ()
fade volume t to seconds = do
  current <- get volume "value"
  call_ volume "cancelScheduledValues" [t]
  call_ volume "setValueAtTime" (current :: Double, t)
  call_ volume "linearRampToValueAtTime" (to, t + seconds)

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
