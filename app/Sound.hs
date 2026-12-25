{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Sound effects with WebAudio, mostly from samples.
module Sound (
  Sound (..),
  Audio,
  new,
  resume,
  play,
  setGa,
  setGlide,
  setVolume,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, guard, join, unless, when)
import Data.Fixed (mod')
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Miso.DSL (JSVal, setField, (!))
import Miso.String (MisoString)
import Mparkour.Config (chargeTime)
import System.Random (randomRIO)
import Web hiding (new)
import Web qualified

-- | README.md credits the recordings.
data Sound
  = -- | A step as if on clouds, with its volume.
    Footstep Double
  | -- | A slingshot or superjump, with its charge.
    Launch Double
  | -- | A landing jump.
    Bhop
  | -- | Picking up an orb.
    OrbPickup
  | CheckpointReached
  | -- | Reaching the last checkpoint.
    CourseFinished
  | Death
  deriving stock (Eq, Show)

-- | The sound system. Silent until the first 'resume' (browsers need a user gesture).
newtype Audio = Audio (IORef (Maybe Synth))

data Synth = Synth
  { ctx :: JSVal
  , master :: JSVal
  , samples :: IORef (Map Sample JSVal)
  -- ^ The recorded sounds that have loaded.
  , flight :: IORef (Maybe Flight)
  , glide :: IORef Glide
  }

data Sample = Caw | Steps | Choir | Checkpoint | Ga | LaunchPart | LaunchFull | BhopNote | GlideLoop
  deriving stock (Eq, Ord)

-- | Their files in web/sounds.
sampleFiles :: [(Sample, MisoString)]
sampleFiles =
  [ (Caw, "crow_caw.wav")
  , (Steps, "footsteps.wav")
  , (Choir, "lun.mp3")
  , (Checkpoint, "checkpoint.wav")
  , (Ga, "ga.wav")
  , (LaunchPart, "launch.wav")
  , (LaunchFull, "launch_full.wav")
  , (BhopNote, "bhop.wav")
  , (GlideLoop, "glide.mp3")
  ]

-- | The GA sound that is playing.
data Flight = Flight
  { volume :: JSVal
  , source :: JSVal
  , charge :: Double
  -- ^ The bar's charge at the last frame.
  }

-- | The glide sound.
data Glide
  = -- | How far into its loop it was when it last stopped (s).
    Silent Double
  | Gliding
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
  synth <- maybe ((Just <$> makeSynth) `orElse` pure Nothing) (pure . Just) =<< readIORef ref
  writeIORef ref synth
  forM_ synth $ \s -> do
    state <- get s.ctx "state"
    when (state == ("suspended" :: MisoString)) $ forget =<< call s.ctx "resume" ()

makeSynth :: IO Synth
makeSynth = do
  ctx <- Web.new "AudioContext" ()
  master <- gainNode ctx 0
  connect master =<< ctx ! "destination"
  samples <- newIORef Map.empty
  forM_ sampleFiles $ \(sample, file) -> background $ do
    response <- fetch ("sounds/" <> file) []
    ok <- get response "ok"
    when ok $ do
      bytes <- contents response "arrayBuffer"
      -- 'await' is lazy: without 'evaluate', playing a sound too early would wait for it.
      loaded <- evaluate =<< await =<< call ctx "decodeAudioData" [bytes]
      modifyIORef' samples (Map.insert sample loaded)
  Synth ctx master samples <$> newIORef Nothing <*> newIORef (Silent 0)

-- | Sets how loud everything is, from 0 to 100.
setVolume :: Audio -> Double -> IO ()
setVolume (Audio ref) volume = readIORef ref >>= mapM_ (\s -> setParam s.master "gain" (volume / 100))

-- * Sounds

play :: Audio -> Sound -> IO ()
play (Audio ref) sound = readIORef ref >>= mapM_ go
  where
    go s = case sound of
      Footstep volume -> withSample s Steps $ \buf -> do
        -- A random step at a random pitch, so that walking doesn't sound like a loop.
        i <- randomRIO (0, 7 :: Int)
        src <- sampleSource s buf =<< gainNode s.ctx volume
        setParam src "playbackRate" =<< randomRIO (0.9, 1.1)
        call_ src "start" (0 :: Double, 0.8 * fromIntegral i :: Double, 0.8 :: Double)
      Launch charge -> do
        t <- now s
        mapM_ (\f -> endFlight t f 1.26 0.3) =<< readIORef s.flight
        writeIORef s.flight Nothing
        if charge >= 1 then playSample s LaunchFull 0.55 else playSample s LaunchPart (0.35 + 0.35 * charge)
      Bhop -> playSample s BhopNote 0.6
      OrbPickup -> playSample s Caw 0.8
      CheckpointReached -> playSample s Checkpoint 1.2
      CourseFinished -> playSample s Choir 0.4
      Death -> tone s "sawtooth" 300 60 0.35 0.12

-- | The GA sound, for the bar's charge while GA is active: a choir that swells as
-- the bar fills, then blooms into a steady chord. When GA ends it sinks away, but
-- 'Launch' ends it upwards. Call it every frame, after 'play'.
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
      writeIORef s.flight =<< maybe (join <$> traverse (start s t) active) (pure . Just) same
    start s t charge = do
      loaded <- Map.lookup Ga <$> readIORef s.samples
      forM loaded $ \buf -> do
        (source, volume) <- loopSource s buf gaLoopStart gaLoopLength
        setParam source "playbackRate" gaFillRate
        call_ source "start" (t, charge * gaFillLength)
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
  hold f.volume t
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
gaFillRate = gaFillLength / chargeTime

-- | The longest the GA sound plays for one GA, in seconds. The longest flights
-- take about 2.
gaSoundLimit :: Double
gaSoundLimit = 5

-- | The glide sound: a choir that loops for as long as the glide lasts. The next glide
-- goes on from where the last one faded out, or swells back up if it is still fading.
-- Call it every frame: it also stops the sound once that has faded out.
setGlide :: Audio -> Bool -> IO ()
setGlide (Audio ref) on = readIORef ref >>= mapM_ go
  where
    go s = do
      t <- now s
      readIORef s.glide >>= \case
        Silent at -> when on $ withSample s GlideLoop $ \buf -> do
          (source, volume) <- loopSource s buf glideLoopStart glideLoopLength
          call_ source "start" (t, glideLoopStart + at)
          fadeIn volume t
          writeIORef s.glide Gliding{volume, source, began = t - at, silentAt = Nothing}
        g@Gliding{volume, source, began, silentAt} -> case silentAt of
          Nothing -> unless on $ do
            fade volume t 0 fadeOut
            writeIORef s.glide g{silentAt = Just (t + fadeOut)}
          Just end
            | t >= end -> do
                call_ source "stop" ()
                writeIORef s.glide (Silent ((end - began) `mod'` glideLoopLength))
            | on -> do
                fadeIn volume t
                writeIORef s.glide g{silentAt = Nothing}
            | otherwise -> pure ()
    fadeIn volume t = fade volume t 1.5 0.35
    fadeOut = 0.6

-- | The part of glide.mp3 that repeats, in seconds. The file goes on for 0.1 s of
-- the loop on both sides, so that decoding and resampling, which blur a file's
-- ends, can't make the seam click.
glideLoopStart, glideLoopLength :: Double
glideLoopStart = 0.1
glideLoopLength = 271950 / 44100

-- * Synthesis

now :: Synth -> IO Double
now s = currentTime s.ctx

gainNode :: JSVal -> Double -> IO JSVal
gainNode ctx level = do
  g <- call ctx "createGain" ()
  setParam g "gain" level
  pure g

-- | Does something with a sample, if it has loaded.
withSample :: Synth -> Sample -> (JSVal -> IO ()) -> IO ()
withSample s sample act = readIORef s.samples >>= mapM_ act . Map.lookup sample

playSample :: Synth -> Sample -> Double -> IO ()
playSample s sample volume = withSample s sample $ \buf -> do
  src <- sampleSource s buf =<< gainNode s.ctx volume
  call_ src "start" ()

-- | A source that plays a loaded sound through a volume node, once started.
sampleSource :: Synth -> JSVal -> JSVal -> IO JSVal
sampleSource s buf g = do
  src <- call s.ctx "createBufferSource" ()
  setField src "buffer" buf
  connect src g
  connect g s.master
  pure src

-- | A silent source that repeats a part of a sound (its start and length), and its volume.
loopSource :: Synth -> JSVal -> Double -> Double -> IO (JSVal, JSVal)
loopSource s buf start len = do
  g <- gainNode s.ctx 0
  source <- sampleSource s buf g
  setField source "loop" True
  setField source "loopStart" start
  setField source "loopEnd" (start + len)
  (source,) <$> g ! "gain"

connect :: JSVal -> JSVal -> IO ()
connect from to = call_ from "connect" [to]

setParam :: JSVal -> MisoString -> Double -> IO ()
setParam node name v = do
  p <- node ! name
  setField p "value" v

-- | Moves a volume from what it is now to another, in some seconds.
fade :: JSVal -> Double -> Double -> Double -> IO ()
fade volume t to seconds = do
  hold volume t
  call_ volume "linearRampToValueAtTime" (to, t + seconds)

-- | Keeps a volume at what it is now, whatever was planned for it.
hold :: JSVal -> Double -> IO ()
hold volume t = do
  current <- get volume "value"
  call_ volume "cancelScheduledValues" [t]
  call_ volume "setValueAtTime" (current :: Double, t)

-- | A sliding tone with a quick attack that then dies away: wave, from, to (Hz), length
-- (s), peak volume.
tone :: Synth -> MisoString -> Double -> Double -> Double -> Double -> IO ()
tone s wave f0 f1 dur peak = do
  t <- now s
  o <- call s.ctx "createOscillator" ()
  setField o "type" wave
  freq <- o ! "frequency"
  call_ freq "setValueAtTime" (f0, t)
  call_ freq "exponentialRampToValueAtTime" (f1, t + dur)
  g <- gainNode s.ctx 0
  volume <- g ! "gain"
  call_ volume "setValueAtTime" (0 :: Double, t)
  call_ volume "linearRampToValueAtTime" (peak, t + attack)
  call_ volume "exponentialRampToValueAtTime" (0.0001 :: Double, t + attack + dur)
  connect o g
  connect g s.master
  call_ o "start" [t]
  call_ o "stop" [t + dur + 0.05]
  where
    attack = 0.005
