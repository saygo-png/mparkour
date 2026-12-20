{- | Input logs that clear each section of the course, from its checkpoint.
Recorded from scripted runs (look at the bot, GA, launch, glide). They are
replays in the same format the game records, so the test checks that the
course stays completable as the rules are tuned (AGENTS.md section 10).
-}
module CourseRuns (sectionRuns) where

import Mparkour.Sim

sectionRuns :: [(Int, [Event])]
sectionRuns = map (fmap concat) runs

-- | Events at one time (ms), all with the same look direction (yaw, pitch).
at :: Double -> Double -> Double -> [EventKind] -> [Event]
at t yaw pitch = map (Event t yaw pitch)

runs :: [(Int, [[Event]])]
runs =
  [
    ( 0
    ,
      [ at 0.0 (-0.12435499454676144) 0.1447219035360875 [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 891.6666666666667 0.14055235223181473 (-0.26176596304687433) [Press Jump]
      , at 1291.6666666666667 0.14055235223181473 (-0.26176596304687433) [Release Crouch, Press Jump]
      , at 1783.3333333333335 0.14055235223181473 (-0.26176596304687433) [Release Jump, Release GuardianAngel]
      ]
    )
  ,
    ( 1
    ,
      [ at 0.0 (-0.0) 0.2776391571196562 [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 716.6666666666667 1.447683738029031e-2 0.3039050771825015 [Press Crouch]
      , at 1116.6666666666667 1.447683738029031e-2 0.3039050771825015 [Release Crouch, Press Jump]
      , at 2516.666666666667 1.447683738029031e-2 0.3039050771825015 [Release Jump, Release GuardianAngel]
      ]
    )
  ,
    ( 2
    ,
      [ at 0.0 (-0.0) 0.1945659126200257 [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 1033.3333333333335 4.881865423194985e-2 1.3936993301236584e-2 [Press Jump]
      , at 1433.3333333333335 4.881865423194985e-2 1.3936993301236584e-2 [Release Crouch, Press Jump]
      , at 2325.0 4.881865423194985e-2 1.3936993301236584e-2 [Release Jump, Release GuardianAngel]
      , at 2333.3333333333335 (-6.272693895449986e-2) (-2.151172192480721e-3) [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 3258.3333333333335 (-3.457671882674587e-2) (-0.19226190269711133) [Press Crouch]
      , at 3658.3333333333335 (-3.457671882674587e-2) (-0.19226190269711133) [Release Crouch, Press Jump]
      , at 6075.0 (-3.457671882674587e-2) (-0.19226190269711133) [Release Jump, Release GuardianAngel]
      ]
    )
  ,
    ( 3
    ,
      [ at 0.0 (-0.3805063771123649) 0.20446216565353467 [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 975.0000000000001 0.15638434204996016 0.49950221886411655 [Press Crouch]
      , at 1375.0 0.15638434204996016 0.49950221886411655 [Release Crouch, Press Jump]
      , at 3850.0000000000005 0.15638434204996016 0.49950221886411655 [Release Jump, Release GuardianAngel]
      ]
    )
  ,
    ( 4
    ,
      [ at 0.0 (-0.0) 0.14154703711758268 [Look, Release Jump, Press GuardianAngel, Press Forward]
      , at 658.3333333333334 8.888071679099411e-3 0.19807653531005778 [Press Jump]
      , at 1058.3333333333335 8.888071679099411e-3 0.19807653531005778 [Release Crouch, Press Jump]
      , at 3125.0 8.888071679099411e-3 0.19807653531005778 [Release Jump, Release GuardianAngel]
      ]
    )
  ]
