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
import Control.Monad (forM, forM_, guard, join, unless, void, when)
import Data.Fixed (mod')
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Miso.DSL (Function (..), JSVal, isUndefined, jsg, setField, (!))
import Miso.FFI (addEventListener)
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

-- | The sound system. Silent until the first 'resume' (browsers need a user gesture).
newtype Audio = Audio (IORef (Maybe Synth))

data Synth = Synth
  { ctx :: JSVal
  , master :: JSVal
  , samples :: IORef (Map MisoString JSVal)
  -- ^ The files of web/sounds that have loaded.
  , flight :: IORef (Maybe Flight)
  , glide :: IORef Glide
  }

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

with :: Audio -> (Synth -> IO ()) -> IO ()
with (Audio ref) act = mapM_ act =<< readIORef ref

-- | Starts or unpauses audio; call it from a click.
resume :: Audio -> IO ()
resume audio@(Audio ref) = do
  synth <- readIORef ref
  when (isNothing synth) $ do
    ctx <- Web.new "AudioContext" ()
    -- Without it, the game is silent.
    missing <- isUndefined ctx
    unless missing $ writeIORef ref . Just =<< makeSynth ctx
  with audio $ \s -> forget =<< call s.ctx "resume" ()

makeSynth :: JSVal -> IO Synth
makeSynth ctx = do
  -- A hidden tab has no frames, which would end a sound that loops.
  document <- jsg "document"
  Function onVisibility <- addEventListener document "visibilitychange" $ \_ -> do
    hidden <- get document "hidden"
    forget =<< call ctx (if hidden then "suspend" else "resume") ()
  keepForever onVisibility
  master <- gainNode ctx 0
  connect master =<< ctx ! "destination"
  samples <- newIORef Map.empty
  files <- filesIn "sounds"
  forM_ files $ \file -> background $ do
    bytes <- (`contents` "arrayBuffer") =<< fetch ("sounds/" <> file) []
    -- 'await' is lazy: without 'evaluate', playing a sound too early would wait for it.
    loaded <- evaluate =<< await =<< call ctx "decodeAudioData" [bytes]
    modifyIORef' samples (Map.insert file loaded)
  Synth ctx master samples <$> newIORef Nothing <*> newIORef (Silent 0)

-- | Sets how loud everything is, from 0 to 100.
setVolume :: Audio -> Double -> IO ()
setVolume audio volume = with audio $ \s -> setParam s.master "gain" (volume / 100)

-- * Sounds

play :: Audio -> Sound -> IO ()
play audio sound = with audio $ \s -> case sound of
  Footstep volume -> do
    -- A random step at a random pitch, so that walking doesn't sound like a loop.
    i <- randomRIO (0, 7 :: Int)
    rate <- randomRIO (0.9, 1.1)
    playSample s "footsteps.wav" volume rate (0 :: Double, 0.8 * fromIntegral i :: Double, 0.8 :: Double)
  Launch charge -> do
    t <- currentTime s.ctx
    mapM_ (\f -> endFlight t f 1.26 0.3) =<< readIORef s.flight
    writeIORef s.flight Nothing
    if charge >= 1 then whole s "launch_full.wav" 0.55 else whole s "launch.wav" (0.35 + 0.35 * charge)
  Bhop -> whole s "bhop.wav" 0.6
  OrbPickup -> whole s "crow_caw.wav" 0.8
  CheckpointReached -> whole s "checkpoint.wav" 0.6
  CourseFinished -> whole s "lun.mp3" 0.4
  Death -> deathTone s
  where
    whole s file volume = playSample s file volume 1 ()
    playSample s file volume rate args = void . withSample s file $ \buf -> do
      (source, _) <- sampleSource s buf volume
      setParam source "playbackRate" rate
      call_ source "start" args

-- | The GA sound, for the bar's charge while GA is active: a choir that swells as
-- the bar fills, then blooms into a steady chord. When GA ends it sinks away, but
-- 'Launch' ends it upwards. Call it every frame, after 'play'.
setGa :: Audio -> Maybe Double -> IO ()
setGa audio active = with audio $ \s -> do
  t <- currentTime s.ctx
  playing <- readIORef s.flight
  let same = do
        f <- playing
        charge <- active
        -- A lower charge is another GA.
        guard (charge >= f.charge)
        pure f{charge}
      start charge = withSample s "ga.wav" $ \buf -> do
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
  when (isNothing same) $ forM_ playing $ \f -> endFlight t f 0.79 gaFadeOut
  writeIORef s.flight =<< maybe (join <$> traverse start active) (pure . Just) same
  where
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

-- | How long the GA sound trails off when GA ends without a launch, and the longest it plays
-- for one GA, in seconds. The longest flights take about 2.
gaFadeOut, gaSoundLimit :: Double
gaFadeOut = 0.7
gaSoundLimit = 5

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

-- | The glide sound: a choir that loops for as long as the glide lasts. The next glide
-- goes on from where the last one faded out, or swells back up if it is still fading.
-- Call it every frame: it also stops the sound once that has faded out.
setGlide :: Audio -> Bool -> IO ()
setGlide audio on = with audio go
  where
    go s = do
      t <- currentTime s.ctx
      readIORef s.glide >>= \case
        Silent at -> when on . void . withSample s "glide.mp3" $ \buf -> do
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

-- | A sliding tone with a quick attack that then dies away.
deathTone :: Synth -> IO ()
deathTone s = do
  t <- currentTime s.ctx
  tone <- call s.ctx "createOscillator" ()
  setField tone "type" ("sawtooth" :: MisoString)
  frequency <- tone ! "frequency"
  call_ frequency "setValueAtTime" (300 :: Double, t)
  call_ frequency "exponentialRampToValueAtTime" (60 :: Double, t + 0.35)
  volume <- throughGain s tone 0
  call_ volume "setValueAtTime" (0 :: Double, t)
  call_ volume "linearRampToValueAtTime" (0.12 :: Double, t + 0.005)
  call_ volume "exponentialRampToValueAtTime" (0.0001 :: Double, t + 0.355)
  call_ tone "start" [t]
  call_ tone "stop" [t + 0.4]

-- * Nodes

gainNode :: JSVal -> Double -> IO JSVal
gainNode ctx level = do
  g <- call ctx "createGain" ()
  g <$ setParam g "gain" level

-- | Does something with a sample, if it has loaded.
withSample :: Synth -> MisoString -> (JSVal -> IO a) -> IO (Maybe a)
withSample s file act = (`forM` act) . Map.lookup file =<< readIORef s.samples

-- | Plays a node, once started, through a gain node. Gives its volume.
throughGain :: Synth -> JSVal -> Double -> IO JSVal
throughGain s node level = do
  g <- gainNode s.ctx level
  connect node g
  connect g s.master
  g ! "gain"

-- | A source that plays a loaded sound, once started, and its volume.
sampleSource :: Synth -> JSVal -> Double -> IO (JSVal, JSVal)
sampleSource s buf level = do
  source <- call s.ctx "createBufferSource" ()
  setField source "buffer" buf
  (source,) <$> throughGain s source level

-- | A silent source that repeats a part of a sound (its start and length), and its volume.
loopSource :: Synth -> JSVal -> Double -> Double -> IO (JSVal, JSVal)
loopSource s buf start len = do
  (source, volume) <- sampleSource s buf 0
  setField source "loop" True
  setField source "loopStart" start
  setField source "loopEnd" (start + len)
  pure (source, volume)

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
