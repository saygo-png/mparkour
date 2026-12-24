-- | Recorded input logs that clear each section of test/maps/test-course.map,
-- so the course stays completable as the rules are tuned (AGENTS.md section 10).
module CourseRuns (sectionRuns) where

import Mparkour.Sim

sectionRuns :: [(Int, [Event])]
sectionRuns = map (fmap concat) runs

at :: Double -> Double -> Double -> [EventKind] -> [Event]
at t yaw pitch = map (Event t yaw pitch)

runs :: [(Int, [[Event]])]
runs =
  [
    ( 0
    ,
      [ at 0.0 (-0.12435499454676144) 0.1447219035360875 [Look, Release Jump, Press GA, Press Forward]
      , at 891.6666666666667 0.14055235223181473 (-0.26176596304687433) [Press Jump]
      , at 1291.6666666666667 0.14055235223181473 (-0.26176596304687433) [Release Crouch, Press Jump]
      , at 1783.3333333333335 0.14055235223181473 (-0.26176596304687433) [Release Jump, Release GA]
      ]
    )
  ,
    ( 1
    ,
      [ at 0.0 (-0.0) 0.2776391571196562 [Look, Release Jump, Press GA, Press Forward]
      , at 716.6666666666667 1.447683738029031e-2 0.3039050771825015 [Press Crouch]
      , at 1116.6666666666667 1.447683738029031e-2 0.3039050771825015 [Release Crouch, Press Jump]
      , at 2516.666666666667 1.447683738029031e-2 0.3039050771825015 [Release Jump, Release GA]
      ]
    )
  ,
    ( 2
    ,
      [ at 0.0 0.0093 0.3433 [Look, Release Jump, Press GA, Press Forward]
      , at 1152.0 0.0266 0.1325 [Press Jump]
      , at 1384.0 0.0488 0.0139 [Release Crouch, Press Jump]
      , at 2144.0 0.0488 0.0139 [Release Jump, Release GA]
      , at 2312.0 (-0.1736) (-0.0562) [Look, Release Jump, Press GA, Press Forward]
      , at 3224.0 0.0994 0.0756 [Press Crouch]
      , at 3584.0 (-0.0346) (-0.1923) [Release Crouch, Press Jump]
      , at 5928.0 (-0.0346) (-0.1923) [Release Jump, Release GA]
      ]
    )
  ,
    ( 3
    ,
      [ at 0.0 (-0.3805063771123649) 0.20446216565353467 [Look, Release Jump, Press GA, Press Forward]
      , at 975.0000000000001 0.15638434204996016 0.49950221886411655 [Press Crouch]
      , at 1375.0 0.15638434204996016 0.49950221886411655 [Release Crouch, Press Jump]
      , at 3850.0000000000005 0.15638434204996016 0.49950221886411655 [Release Jump, Release GA]
      ]
    )
  ,
    ( 4
    ,
      [ at 0.0 0.0845 0.2496 [Look, Release Jump, Press GA, Press Forward]
      , at 904.0 0.0824 0.0162 [Press Jump]
      , at 1192.0 0.0089 0.1981 [Release Crouch, Press Jump]
      , at 3320.0 0.0089 0.1981 [Release Jump, Release GA]
      ]
    )
  ]
