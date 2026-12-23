{-# LANGUAGE OverloadedStrings #-}

-- | Frame timing for the HUD: how long frames take against the screen's
-- refresh, and how many miss it. The average fps hides single slow frames;
-- this shows them.
module FrameStats (
  FrameStats,
  noFrames,
  record,
  view,
) where

import Data.List (sort)
import Miso (View, text)
import Miso.Html.Element (div_)
import Miso.Html.Property (class_)
import Miso.String (ms)
import Miso.Svg.Element (polyline_, svg_)
import Miso.Svg.Property (fill_, points_, stroke_, viewBox_)
import Text.Printf (printf)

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
    gap = maybe (budget s) ((t -) . fst) (headMay s.gaps)
    -- A gap of one and a half refreshes means one was skipped. Long ones
    -- (pauses, a hidden tab) aren't counted.
    miss = length s.gaps >= 30 && gap > 1.5 * budget s && gap < 1000
    headMay = \case
      x : _ -> Just x
      [] -> Nothing

-- | The screen's refresh interval: the median gap, as most frames make it.
budget :: FrameStats -> Double
budget s = case drop (length gs `div` 2) (sort gs) of
  g : _ -> g
  [] -> 1000 / 60
  where
    gs = map snd s.gaps

view :: FrameStats -> View a b model action
view s =
  div_
    [class_ "frames"]
    [ div_ [] [text (ms (printf "budget %.2f ms (%.0f Hz)" b (1000 / b) :: String))]
    , div_ [] [text (ms (printf "worst in 1 s %.2f ms" worst :: String))]
    , div_ [] [text (ms (printf "draw %.2f ms" s.drawMs :: String))]
    , div_ [] [text (ms (show (length s.missed)) <> " missed in 10 s, " <> ms (show s.missedTotal) <> " in all")]
    , -- The gaps of the last 2 s, oldest on the left; the line is the budget.
      svg_
        [viewBox_ ("0 0 " <> ms (show width) <> " 30"), fill_ "none"]
        [ polyline_ [points_ (line [(0, b), (width, b)]), stroke_ "var(--fg4)"]
        , polyline_ [points_ (line (zip [width, width - 1 ..] (map snd s.gaps))), stroke_ "var(--yellow)"]
        ]
    ]
  where
    b = budget s
    worst = foldl' max 0 [g | (at, g) <- s.gaps, at > maybe 0 fst (headOf s.gaps) - 1000]
    headOf = \case
      x : _ -> Just x
      [] -> Nothing
    width = 300 :: Int
    -- Three budgets fill the height.
    line ps = ms (unwords [show x <> "," <> show (30 - min 30 (10 * g / b)) | (x, g) <- ps])
