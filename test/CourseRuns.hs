{- | Input logs that clear each section of the course, from its checkpoint.
Recorded from scripted runs (look at the bot, GA, launch, glide). They are
replays in the same format the game records, so the test checks that the
course stays completable as the rules are tuned (AGENTS.md section 10).
-}
module CourseRuns (sectionRuns) where

import Mparkour.Sim

sectionRuns :: [(Int, [Event])]
sectionRuns =
  [
    ( 0
    ,
      [ Event{evTime = 0.0, evYaw = -0.18534794999569476, evPitch = 8.274050867531034e-2, evKind = Look}
      , Event{evTime = 0.0, evYaw = -0.18534794999569476, evPitch = 8.274050867531034e-2, evKind = Release Jump}
      , Event{evTime = 0.0, evYaw = -0.18534794999569476, evPitch = 8.274050867531034e-2, evKind = Press GuardianAngel}
      , Event{evTime = 0.0, evYaw = -0.18534794999569476, evPitch = 8.274050867531034e-2, evKind = Press Forward}
      , Event{evTime = 600.0, evYaw = -2.1164825553473793e-2, evPitch = 0.1797962264129279, evKind = Press Jump}
      , Event{evTime = 1000.0000000000001, evYaw = -2.1164825553473793e-2, evPitch = 0.1797962264129279, evKind = Release GuardianAngel}
      , Event{evTime = 1000.0000000000001, evYaw = -2.1164825553473793e-2, evPitch = 0.1797962264129279, evKind = Release Crouch}
      , Event{evTime = 1000.0000000000001, evYaw = -2.1164825553473793e-2, evPitch = 0.1797962264129279, evKind = Press Jump}
      ]
    )
  ,
    ( 1
    ,
      [ Event{evTime = 0.0, evYaw = -0.0, evPitch = 0.193385958241918, evKind = Look}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 0.193385958241918, evKind = Release Jump}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 0.193385958241918, evKind = Press GuardianAngel}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 0.193385958241918, evKind = Press Forward}
      , Event{evTime = 608.3333333333334, evYaw = 0.12687511580640953, evPitch = -0.16510990607191078, evKind = Press Crouch}
      , Event{evTime = 1008.3333333333334, evYaw = 0.12687511580640953, evPitch = -0.16510990607191078, evKind = Release GuardianAngel}
      , Event{evTime = 1008.3333333333334, evYaw = 0.12687511580640953, evPitch = -0.16510990607191078, evKind = Release Crouch}
      , Event{evTime = 1008.3333333333334, evYaw = 0.12687511580640953, evPitch = -0.16510990607191078, evKind = Press Jump}
      ]
    )
  ,
    ( 2
    ,
      [ Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Look}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Release Jump}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Press GuardianAngel}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Press Forward}
      , Event{evTime = 825.0000000000001, evYaw = 0.21526717772868126, evPitch = 0.42801392795207505, evKind = Release GuardianAngel}
      , Event{evTime = 1225.0, evYaw = 0.21526717772868126, evPitch = 0.42801392795207505, evKind = Release GuardianAngel}
      , Event{evTime = 1225.0, evYaw = 0.21526717772868126, evPitch = 0.42801392795207505, evKind = Release Crouch}
      , Event{evTime = 1225.0, evYaw = 0.21526717772868126, evPitch = 0.42801392795207505, evKind = Press Jump}
      , Event{evTime = 2333.3333333333335, evYaw = -0.0, evPitch = 0.12922543290617108, evKind = Look}
      , Event{evTime = 2333.3333333333335, evYaw = -0.0, evPitch = 0.12922543290617108, evKind = Release Jump}
      , Event{evTime = 2333.3333333333335, evYaw = -0.0, evPitch = 0.12922543290617108, evKind = Press GuardianAngel}
      , Event{evTime = 2333.3333333333335, evYaw = -0.0, evPitch = 0.12922543290617108, evKind = Press Forward}
      , Event{evTime = 3025.0, evYaw = -0.10406373081685244, evPitch = 0.35972691385272904, evKind = Press Jump}
      , Event{evTime = 3425.0000000000005, evYaw = -0.10406373081685244, evPitch = 0.35972691385272904, evKind = Release GuardianAngel}
      , Event{evTime = 3425.0000000000005, evYaw = -0.10406373081685244, evPitch = 0.35972691385272904, evKind = Release Crouch}
      , Event{evTime = 3425.0000000000005, evYaw = -0.10406373081685244, evPitch = 0.35972691385272904, evKind = Press Jump}
      ]
    )
  ,
    ( 3
    ,
      [ Event{evTime = 0.0, evYaw = -0.4899573262537283, evPitch = 7.924546391769005e-2, evKind = Look}
      , Event{evTime = 0.0, evYaw = -0.4899573262537283, evPitch = 7.924546391769005e-2, evKind = Release Jump}
      , Event{evTime = 0.0, evYaw = -0.4899573262537283, evPitch = 7.924546391769005e-2, evKind = Press GuardianAngel}
      , Event{evTime = 0.0, evYaw = -0.4899573262537283, evPitch = 7.924546391769005e-2, evKind = Press Forward}
      , Event{evTime = 850.0000000000001, evYaw = 0.2169002449388916, evPitch = -5.4156173505813816e-2, evKind = Press Crouch}
      , Event{evTime = 1250.0, evYaw = 0.2169002449388916, evPitch = -5.4156173505813816e-2, evKind = Release GuardianAngel}
      , Event{evTime = 1250.0, evYaw = 0.2169002449388916, evPitch = -5.4156173505813816e-2, evKind = Release Crouch}
      , Event{evTime = 1250.0, evYaw = 0.2169002449388916, evPitch = -5.4156173505813816e-2, evKind = Press Jump}
      , Event{evTime = 2358.3333333333335, evYaw = 0.3945468879751579, evPitch = -0.36777765998666323, evKind = Look}
      , Event{evTime = 2358.3333333333335, evYaw = 0.3945468879751579, evPitch = -0.36777765998666323, evKind = Release Jump}
      , Event{evTime = 2358.3333333333335, evYaw = 0.3945468879751579, evPitch = -0.36777765998666323, evKind = Press GuardianAngel}
      , Event{evTime = 2358.3333333333335, evYaw = 0.3945468879751579, evPitch = -0.36777765998666323, evKind = Press Forward}
      , Event{evTime = 2541.666666666667, evYaw = 0.16329221995544835, evPitch = 0.8478984867004351, evKind = Press Crouch}
      , Event{evTime = 2941.666666666667, evYaw = 0.16329221995544835, evPitch = 0.8478984867004351, evKind = Release GuardianAngel}
      , Event{evTime = 2941.666666666667, evYaw = 0.16329221995544835, evPitch = 0.8478984867004351, evKind = Release Crouch}
      , Event{evTime = 2941.666666666667, evYaw = 0.16329221995544835, evPitch = 0.8478984867004351, evKind = Press Jump}
      ]
    )
  ,
    ( 4
    ,
      [ Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Look}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Release Jump}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Press GuardianAngel}
      , Event{evTime = 0.0, evYaw = -0.0, evPitch = 1.7498213869856578e-2, evKind = Press Forward}
      , Event{evTime = 716.6666666666667, evYaw = -6.562366258609677e-2, evPitch = 0.5435377159815481, evKind = Press Jump}
      , Event{evTime = 1116.6666666666667, evYaw = -6.562366258609677e-2, evPitch = 0.5435377159815481, evKind = Release GuardianAngel}
      , Event{evTime = 1116.6666666666667, evYaw = -6.562366258609677e-2, evPitch = 0.5435377159815481, evKind = Release Crouch}
      , Event{evTime = 1116.6666666666667, evYaw = -6.562366258609677e-2, evPitch = 0.5435377159815481, evKind = Press Jump}
      ]
    )
  ]
