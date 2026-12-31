-- | Frame timing for the HUD: how long frames take against the screen's
-- refresh, and how many miss it. The average fps hides single slow frames;
-- this shows them.
module Mparkour.FrameStats where

-- | Counts the frames of each second.
data Fps = Fps
  { average :: Double
  -- ^ Of the last whole second, so that it stays long enough to read.
  , since :: Double
  -- ^ When the second being counted began, in ms.
  , counted :: Int
  -- ^ The frames in it so far.
  }

noFps :: Fps
noFps = Fps{average = 0, since = 0, counted = 0}

-- | Counts a frame that started at this time.
countFrame :: Double -> Fps -> Fps
countFrame t f
  | elapsed >= 1000 = Fps{average = 1000 * fromIntegral counted / elapsed, since = t, counted = 0}
  | otherwise = f{counted}
  where
    elapsed = t - f.since
    counted = f.counted + 1

data FrameStats = FrameStats
  { gaps :: [(Double, Double)]
  -- ^ The last 2 s of frames, newest first: when each started and how long
  --   since the one before (ms).
  , missed :: [Double]
  -- ^ When frames missed the refresh, in the last 10 s, newest first.
  , missedTotal :: Int
  , drawMs :: Double
  -- ^ How long the last frame took to draw (three.js and the scene updates).
  }
  deriving stock (Eq)

noFrames :: FrameStats
noFrames = FrameStats{gaps = [], missed = [], missedTotal = 0, drawMs = 0}

-- | A frame that started at this time (the animation frame's timestamp, ms).
recordFrame :: Double -> FrameStats -> FrameStats
recordFrame t s =
  s
    { gaps = takeWhile ((> t - 2000) . fst) ((t, gap) : s.gaps)
    , missed = takeWhile (> t - 10000) (if miss then t : s.missed else s.missed)
    , missedTotal = s.missedTotal + fromEnum miss
    }
  where
    -- The first frame has none before it: call it one refresh, as 0 would be the budget.
    gap = maybe (budget s) ((t -) . fst) (listToMaybe s.gaps)
    -- A gap of one and a half refreshes means one was skipped. Long ones
    -- (pauses, a hidden tab) aren't counted.
    miss = length s.gaps >= 30 && gap > 1.5 * budget s && gap < 1000

-- | The screen's refresh interval: the median gap, as most frames make it.
budget :: FrameStats -> Double
budget s = fromMaybe (1000 / 60) (listToMaybe (drop (length gs `div` 2) (sort gs)))
  where
    gs = map snd s.gaps
