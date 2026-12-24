{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Sound effects and music with WebAudio, mostly from samples.
module Sound (
  Sound (..),
  Audio,
  new,
  resume,
  play,
  setGa,
  setGlide,
  setVolumes,
  intensity,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, guard, unless, when)
import Data.Fixed (mod')
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Miso.DSL (JSVal, jsg, setField, (!))
import Miso.String (MisoString)
import Mparkour.Config (chargeTime)
import System.Random (randomRIO)
import Web hiding (new)
import Web qualified

data Sound
  = -- | A step on the ground, as if on clouds, with its volume (web/sounds/footsteps.wav,
    -- its choir CC BY-NC 4.0 by GregorQuendel).
    Footstep Double
  | -- | A slingshot or superjump, with its charge (web/sounds/launch.wav, and
    -- launch_full.wav for a full bar, CC BY-NC 4.0 by GregorQuendel).
    Launch Double
  | -- | A landing jump: one note of the GA sound's recording (web/sounds/bhop.wav,
    -- CC BY-NC 4.0 by GregorQuendel).
    Bhop
  | -- | Picking up an orb: a crow's caw (web/sounds/crow_caw.wav, CC0 by zeroisnotnull).
    OrbPickup
  | -- | A note of a jouhikko, a bowed lyre (web/sounds/checkpoint.wav, CC BY 4.0 by jurpobiltema).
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
  -- ^ The volume of all effects.
  , music :: JSVal
  -- ^ The volume of the music.
  , listener :: JSVal
  -- ^ Hears the music at full volume, for 'intensity'.
  , samples :: IORef (Map Sample JSVal)
  -- ^ The recorded sounds that have loaded.
  , flight :: IORef (Maybe Flight)
  , glide :: IORef Glide
  }

-- | A recorded sound.
data Sample = Caw | Steps | Choir | Checkpoint | Ga | LaunchPart | LaunchFull | BhopNote | GlideLoop | Music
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
  , (Music, "music.mp3")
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
  synth <- readIORef ref
  synth' <- maybe ((Just <$> makeSynth) `orElse` pure Nothing) (pure . Just) synth
  writeIORef ref synth'
  forM_ synth' $ \s -> do
    state <- get s.ctx "state"
    when (state == ("suspended" :: MisoString)) $ forget =<< call s.ctx "resume" ()

makeSynth :: IO Synth
makeSynth = do
  ctx <- Web.new "AudioContext" ()
  master <- gainNode ctx 0
  music <- gainNode ctx 0
  forM_ [master, music] $ \volume -> connect volume =<< ctx ! "destination"
  listener <- call ctx "createAnalyser" ()
  -- It smooths the bass over about half a second. The quiet parts are near the low
  -- end and the swells near the high one.
  forM_ [("fftSize", 256), ("smoothingTimeConstant", 0.98), ("minDecibels", -62), ("maxDecibels", -34)] $ \(name, x) -> setField listener name (x :: Double)
  connect listener music
  samples <- newIORef Map.empty
  forM_ sampleFiles $ \(sample, file) -> background $ do
    response <- await =<< call (jsg "window") "fetch" ["sounds/" <> file]
    ok <- get response "ok"
    when ok $ do
      bytes <- await =<< call response "arrayBuffer" ()
      -- `await` is lazy: without `evaluate`, playing a sound too early would wait for it, and stop the game.
      loaded <- evaluate =<< await =<< call ctx "decodeAudioData" [bytes]
      modifyIORef' samples (Map.insert sample loaded)
      when (sample == Music) $ do
        source <- loopSource ctx loaded musicLoopLength
        connect source listener
        call_ source "start" (0 :: Double, loopMargin)
  Synth ctx master music listener samples <$> newIORef Nothing <*> newIORef (Silent 0)

-- | Sets how loud the music and the effects are, from 0 to 100.
setVolumes :: Audio -> Double -> Double -> IO ()
setVolumes (Audio ref) music effects = readIORef ref >>= mapM_ (\s -> setParam s.music "gain" (music / 100) >> setParam s.master "gain" (effects / 100))

-- | How strong the music's deep swells are now, from 0 to 1, whatever its volume.
intensity :: Audio -> IO Double
intensity (Audio ref) = maybe (pure 0) (bass . (.listener)) =<< readIORef ref

stepCount :: Int
stepCount = 8

stepLength :: Double
stepLength = 0.8

-- * Sounds

play :: Audio -> Sound -> IO ()
play (Audio ref) sound = readIORef ref >>= mapM_ go
  where
    go s = case sound of
      Footstep volume -> withSample s Steps $ \buf -> do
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
        if charge >= 1 then playSample s LaunchFull 0.55 else playSample s LaunchPart (0.35 + 0.35 * charge)
      Bhop -> playSample s BhopNote 0.6
      OrbPickup -> playSample s Caw 0.8
      CheckpointReached -> playSample s Checkpoint 0.8
      CourseFinished -> playSample s Choir 0.4
      Death -> tone s "sawtooth" 300 60 0.35 0.12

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
      loaded <- Map.lookup Ga <$> readIORef s.samples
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
-- goes on for 0.1 s of the loop after that, like 'loopMargin'.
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

-- | The glide sound: a choir that loops for as long as the glide lasts, fading
-- in and out (web/sounds/glide.mp3, CC0 by Blacksmith52). The next glide goes on
-- from where the last one faded out, or swells back up if it is still fading.
-- Call it every frame: it also stops the sound once that has faded out.
setGlide :: Audio -> Bool -> IO ()
setGlide (Audio ref) on = readIORef ref >>= mapM_ go
  where
    go s = do
      t <- now s
      readIORef s.glide >>= \case
        Silent at -> when on $ withSample s GlideLoop $ \buf -> do
          g <- gainNode s.ctx 0
          source <- loopSource s.ctx buf glideLoopLength
          connect source g
          connect g s.master
          call_ source "start" (t, loopMargin + at)
          volume <- g ! "gain"
          fadeIn volume t
          writeIORef s.glide Gliding{volume, source, began = t - at, silentAt = Nothing}
        Gliding{volume, source, began, silentAt} -> case silentAt of
          Nothing -> unless on $ do
            fade volume t 0 fadeOut
            writeIORef s.glide Gliding{volume, source, began, silentAt = Just (t + fadeOut)}
          Just end
            | t >= end -> do
                call_ source "stop" ()
                writeIORef s.glide (Silent ((end - began) `mod'` glideLoopLength))
            | on -> do
                fadeIn volume t
                writeIORef s.glide Gliding{volume, source, began, silentAt = Nothing}
            | otherwise -> pure ()
    fadeIn volume t = fade volume t 1.5 0.35
    fadeOut = 0.6

-- | The parts of glide.mp3 and music.mp3 that repeat, in seconds.
glideLoopLength, musicLoopLength :: Double
glideLoopLength = 271950 / 44100
musicLoopLength = 6618972 / 44100

-- | How long a file goes on with the loop before it starts and after it ends, in
-- seconds, so that decoding and resampling, which blur a file's ends, can't make the
-- seam click.
loopMargin :: Double
loopMargin = 0.1

-- | A source that repeats the part of a sound between its 'loopMargin's.
loopSource :: JSVal -> JSVal -> Double -> IO JSVal
loopSource ctx buf len = do
  source <- call ctx "createBufferSource" ()
  setField source "buffer" buf
  setField source "loop" True
  setField source "loopStart" loopMargin
  setField source "loopEnd" (loopMargin + len)
  pure source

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

-- | Plays a sample at a volume.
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

-- | Quick attack to a peak, then exponential decay: the shape of a tone.
envelope :: JSVal -> Double -> Double -> Double -> Double -> IO ()
envelope g t attack decay peak = do
  v <- g ! "gain"
  call_ v "setValueAtTime" (0 :: Double, t)
  call_ v "linearRampToValueAtTime" (peak, t + attack)
  call_ v "exponentialRampToValueAtTime" (0.0001 :: Double, t + attack + decay)

-- | A sliding tone: wave, from, to (Hz), length (s), peak volume.
tone :: Synth -> MisoString -> Double -> Double -> Double -> Double -> IO ()
tone s wave f0 f1 dur peak = do
  t <- now s
  o <- call s.ctx "createOscillator" ()
  setField o "type" wave
  freq <- o ! "frequency"
  call_ freq "setValueAtTime" (f0, t)
  call_ freq "exponentialRampToValueAtTime" (f1, t + dur)
  g <- gainNode s.ctx 0
  envelope g t 0.005 dur peak
  connect o g
  connect g s.master
  call_ o "start" [t]
  call_ o "stop" [t + dur + 0.05]
