-- | Sound effects with WebAudio, mostly from samples, which README.md credits.
module Sound (Audio, new, resume, play, setGa, setGlide, setVolume) where

import Data.Fixed (mod')
import Data.Map.Strict qualified as Map
import Miso.FFI (addEventListener)
import Mparkour.Model (Sound (..))
import System.Random (randomRIO)
import Web

-- | The sound system. Silent until the first 'resume' (browsers need a user gesture).
newtype Audio = Audio (IORef (Maybe Synth))

data Synth = Synth
  { ctx :: JSVal
  , master :: JSVal
  , samples :: IORef (Map MisoString JSVal)
  -- ^ The files of web/sounds that have loaded.
  , flight :: IORef (Maybe Flight)
  , song :: IORef (NonEmpty Chord)
  -- ^ The chord of the last launch, then those to come.
  , launched :: IORef Double
  -- ^ When the last launch was.
  , glide :: IORef Glide
  }

-- | The notes of the GA that is playing.
data Flight = Flight
  { voices :: [Voice]
  , charge :: Double
  -- ^ The bar's charge at the last frame.
  }

-- | A sung note.
data Voice = Voice {volume :: JSVal, source :: JSVal}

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
    ctx <- newJS "AudioContext" ()
    -- Without it, the game is silent.
    missing <- isUndefined ctx
    unless missing $ writeIORef ref . Just =<< makeSynth ctx
  with audio $ \s -> forget =<< call s.ctx "resume" ()

makeSynth :: JSVal -> IO Synth
makeSynth ctx = do
  -- A hidden tab has no frames, which would end a sound that loops.
  document <- jsg "document"
  Function onVisibility <- addEventListener document "visibilitychange" $ \_ -> do
    hidden <- prop document "hidden"
    forget =<< call ctx (if hidden then "suspend" else "resume") ()
  keepForever onVisibility
  master <- gainNode ctx 0
  connect master =<< ctx ! "destination"
  samples <- newIORef Map.empty
  files <- filesIn "sounds"
  forM_ files $ \file -> background $ do
    bytes <- (`contents` "arrayBuffer") =<< fetch ("sounds/" <> file) []
    -- 'await' is lazy: without 'evaluateWHNF', playing a sound too early would wait for it.
    loaded <- evaluateWHNF =<< await =<< call ctx "decodeAudioData" [bytes]
    modifyIORef' samples (Map.insert file loaded)
  Synth ctx master samples <$> newIORef Nothing <*> newIORef theSong <*> newIORef (-1) <*> newIORef (Silent 0)

-- | Sets how loud everything is, from 0 to 100.
setVolume :: Audio -> Double -> IO ()
setVolume audio volume = with audio $ \s -> setParam s.master "gain" (volume / 100)

-- * The song

-- | A step of the song that playing makes, with notes as MIDI numbers. Every GA goes toward
-- the next one, and its launch gets there.
data Chord = Chord
  { rising :: [Double]
  -- ^ What GA stacks up on the way here. It wants to go on, and each note is near one of 'home'.
  , home :: [Double]
  -- ^ The launch.
  , bounce :: Double
  -- ^ The bhop.
  }

-- | In A flat major, which the glide and the other sounds are in. The glide fits all its chords.
theSong :: NonEmpty Chord
theSong =
  -- E flat, which leads back to the start.
  Chord [56, 63, 65, 68, 72] [51, 58, 68, 70] 75
    :| [ -- F minor
         Chord [51, 58, 61, 65, 70] [53, 60, 68, 72] 68
       , -- D flat
         Chord [53, 60, 63, 67, 72] [49, 56, 65, 73] 65
       , -- A flat
         Chord [49, 56, 63, 65, 70] [56, 63, 68, 72] 75
       ]

-- | The song from its next chord on.
onward :: NonEmpty Chord -> NonEmpty Chord
onward (now :| later) = maybe (now :| []) (<> (now :| [])) (nonEmpty later)

-- | Sings a note from a time on, at a loudness that it takes some seconds to reach. It then
-- dies away with a time constant, or lasts until 'letGo'.
sing :: Synth -> Double -> Double -> Double -> Double -> Maybe Double -> IO (Maybe Voice)
sing s t note loudness rise dying = withSample s "choir.mp3" $ \buf -> do
  (source, volume) <- loopSource s buf start sungLength
  setParam source "playbackRate" (semitones (note - sung))
  call_ source "start" (t, start)
  call_ volume "setValueAtTime" (0 :: Double, t)
  call_ volume "linearRampToValueAtTime" (loudness, t + rise)
  case dying of
    Just seconds -> do
      call_ volume "setTargetAtTime" (0 :: Double, t + rise, seconds)
      call_ source "stop" [t + rise + 9 * seconds]
    -- Scheduled now, so that nothing can leave it droning: not an endless
    -- GA, and not a game that stopped updating.
    Nothing -> do
      call_ volume "setValueAtTime" (loudness, t + longest - 1)
      call_ volume "linearRampToValueAtTime" (0 :: Double, t + longest)
      call_ source "stop" [t + longest]
  pure Voice{volume, source}
  where
    -- The file has E flat 3, B flat 3, F 4 and C 5, each like 'glideLoopStart'.
    nearest = max 0 (min 3 (round ((note - 51) / 7))) :: Int
    sung = 51 + 7 * fromIntegral nearest
    start = 0.1 + (sungLength + 0.2) * fromIntegral nearest
    sungLength = 1.6
    longest = 5

-- | Lets a note die away with a time constant.
letGo :: Double -> Double -> Voice -> IO ()
letGo t seconds Voice{volume, source} = do
  hold volume t
  call_ volume "setTargetAtTime" (0 :: Double, t, seconds)
  call_ source "stop" [t + 9 * seconds]

-- | How many times as fast a sound plays to be some semitones higher.
semitones :: Double -> Double
semitones n = 2 ** (n / 12)

-- * Sounds

play :: Audio -> Sound -> IO ()
play audio sound = with audio $ \s -> case sound of
  Footstep volume -> do
    -- A random step at a random pitch, so that walking doesn't sound like a loop.
    i <- randomRIO (0, 7 :: Int)
    rate <- randomRIO (0.9, 1.1)
    playSample s "footsteps.wav" volume rate (0 :: Double, 0.8 * fromIntegral i :: Double, 0.8 :: Double)
  Launch charge -> do
    t <- soon s
    mapM_ (mapM_ (letGo t 0.07) . (.voices)) =<< readIORef s.flight
    writeIORef s.flight Nothing
    writeIORef s.launched t
    modifyIORef' s.song onward
    chord :| _ <- readIORef s.song
    let (loudness, seconds) = if charge >= 1 then (0.43, 0.5) else (0.31, 0.32)
    -- Strummed upwards.
    forM_ (zip [t, t + 0.02 ..] chord.home) $ \(at, note) -> sing s at note loudness 0.03 (Just seconds)
  Bhop -> do
    t <- soon s
    chord :| _ <- readIORef s.song
    -- It springs up to its note.
    voice <- sing s t chord.bounce 0.65 0.015 (Just 0.1)
    forM_ voice $ \v -> do
      rate <- v.source ! "playbackRate"
      pitch <- prop rate "value"
      call_ rate "setValueAtTime" (pitch * semitones (-5), t)
      call_ rate "exponentialRampToValueAtTime" (pitch :: Double, t + 0.07)
  OrbPickup -> whole s "crow_caw.wav" 0.8
  CheckpointReached -> whole s "checkpoint.wav" 0.5
  -- From A major.
  CourseFinished -> playSample s "lun.mp3" 0.4 (semitones (-0.7)) ()
  Death -> deathTone s
  where
    whole s file volume = playSample s file volume 1 ()
    playSample s file volume rate args = void . withSample s file $ \buf -> do
      (source, _) <- sampleSource s buf volume
      setParam source "playbackRate" rate
      call_ source "start" args

-- | The GA sound, for the bar's charge while GA is active: the notes of a chord that join in
-- as the bar fills. When GA ends they die away, and a 'Launch' takes them to the next chord.
-- Call it every frame, after 'play'.
setGa :: Audio -> Maybe Double -> IO ()
setGa audio active = with audio $ \s -> do
  t <- soon s
  playing <- readIORef s.flight
  let same = do
        f <- playing
        charge <- active
        -- A lower charge is another GA.
        guard (charge >= f.charge)
        pure f{charge}
      start charge = do
        chord :| _ <- onward <$> readIORef s.song
        voices <- forM (zip [0, 0, 0.3, 0.6, 1] chord.rising) $ \(joins, note) ->
          sing s (t + max 0 (joins - charge) * chargeTime) note 0.2 0.15 Nothing
        pure Flight{voices = catMaybes voices, charge}
  when (isNothing same) $ forM_ playing $ mapM_ (letGo t 0.15) . (.voices)
  writeIORef s.flight =<< maybe (traverse start active) (pure . Just) same

-- | The glide sound: a choir that loops for as long as the glide lasts. The next glide
-- goes on from where the last one faded out, or swells back up if it is still fading.
-- Call it every frame: it also stops the sound once that has faded out.
setGlide :: Audio -> Bool -> IO ()
setGlide audio held = with audio go
  where
    go s = do
      t <- soon s
      launched <- readIORef s.launched
      -- A launch opens it, so that a glide after it goes on with a sound that is there already.
      let gliding = held || t - launched < 0.6
      readIORef s.glide >>= \case
        Silent at -> when gliding . void . withSample s "glide.mp3" $ \buf -> do
          (source, volume) <- loopSource s buf glideLoopStart glideLoopLength
          call_ source "start" (t, glideLoopStart + at)
          fadeIn volume t
          writeIORef s.glide Gliding{volume, source, began = t - at, silentAt = Nothing}
        g@Gliding{volume, source, began, silentAt} -> case silentAt of
          Nothing -> unless gliding $ do
            fade volume t 0 fadeOut
            writeIORef s.glide g{silentAt = Just (t + fadeOut)}
          Just end
            | t >= end -> do
                call_ source "stop" ()
                writeIORef s.glide (Silent ((end - began) `mod'` glideLoopLength))
            | gliding -> do
                fadeIn volume t
                writeIORef s.glide g{silentAt = Nothing}
            | otherwise -> pass
    fadeIn volume t = fade volume t 0.45 0.15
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
  t <- soon s
  tone <- call s.ctx "createOscillator" ()
  setField tone "type" ("sawtooth" :: MisoString)
  frequency <- tone ! "frequency"
  call_ frequency "setValueAtTime" (300 :: Double, t)
  call_ frequency "exponentialRampToValueAtTime" (60 :: Double, t + 0.35)
  volume <- throughGain s tone 0
  fade volume t 0.12 0.005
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

-- | The time to plan changes of a sound for: a change planned for a time that has passed by
-- the time it is heard would click.
soon :: Synth -> IO Double
soon s = (+ 0.01) <$> currentTime s.ctx

-- | Keeps a volume at what it is now, whatever was planned for it.
hold :: JSVal -> Double -> IO ()
hold volume t = do
  current <- prop volume "value"
  call_ volume "cancelScheduledValues" [t]
  call_ volume "setValueAtTime" (current :: Double, t)
