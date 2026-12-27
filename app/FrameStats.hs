{-# LANGUAGE OverloadedStrings #-}

-- | Frame timing for the HUD: how long frames take against the screen's
-- refresh, and how many miss it. The average fps hides single slow frames;
-- this shows them.
module FrameStats (
  Fps (..),
  noFps,
  countFrame,
  FrameStats,
  noFrames,
  record,
  view,
) where

import Data.List (sort)
import Data.Maybe (fromMaybe, listToMaybe)
import Miso (View, text)
import Miso.Html.Element (div_)
import Miso.Html.Property (class_)
import Miso.String (ms)
import Miso.Svg.Element (polyline_, svg_)
import Miso.Svg.Property (fill_, points_, stroke_, viewBox_)
import Text.Printf (printf)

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

-- | A frame that started at this time (the animation frame's timestamp, ms),
-- and how long the one before took to draw.
record :: Double -> Double -> FrameStats -> FrameStats
record t draw s =
  FrameStats
    { gaps = takeWhile ((> t - 2000) . fst) ((t, gap) : s.gaps)
    , missed = takeWhile (> t - 10000) (if miss then t : s.missed else s.missed)
    , missedTotal = s.missedTotal + fromEnum miss
    , drawMs = draw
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

view :: FrameStats -> View a b model action
view s =
  div_
    [class_ "frames"]
    [ row (printf "budget %.2f ms (%.0f Hz)" b (1000 / b))
    , row (printf "worst in 1 s %.2f ms" worst)
    , row (printf "draw %.2f ms" s.drawMs)
    , row (printf "%d missed in 10 s, %d in all" (length s.missed) s.missedTotal)
    , -- The gaps of the last 2 s, oldest on the left; the line is the budget.
      svg_
        [viewBox_ ("0 0 " <> ms (show width) <> " 30"), fill_ "none"]
        [ polyline_ [points_ (line [(0, b), (width, b)]), stroke_ "var(--fg4)"]
        , polyline_ [points_ (line (zip [width, width - 1 ..] (map snd s.gaps))), stroke_ "var(--yellow)"]
        ]
    ]
  where
    row content = div_ [] [text (ms (content :: String))]
    b = budget s
    worst = foldl' max 0 [g | (at, g) <- s.gaps, at > maybe 0 fst (listToMaybe s.gaps) - 1000]
    width = 300 :: Int
    -- Three budgets fill the height.
    line ps = ms (unwords [show x <> "," <> show (30 - min 30 (10 * g / b)) | (x, g) <- ps])
