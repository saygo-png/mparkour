-- | Which keys do what.
module Mparkour.Bindings where

import Data.Foldable (asum)
import Mparkour.Player (Action (..))
import Mparkour.Prelude

data Command
  = Act Action
  | -- | Jump held for one tick, however long the key is.
    TapJump
  | BackToCheckpoint
  | RestartRun
  | SkipBack
  | SkipForward
  | -- | Shows or hides the ways to the next checkpoint.
    ShowWays
  | -- | Picks another of them.
    NextWay
  deriving stock (Show, Read, Eq, Ord)

-- | A key by its place on the keyboard, as in the browser's @event.code@, or
-- @Mouse1@ (left), @Mouse2@...
type Key = String

-- | Keys held together, in the order they were pressed.
type Chord = [Key]

-- | A command can be here any number of times.
type Bindings = [(Command, Chord)]

-- | What the menu calls each command, in its order, and the keys that it has until the player changes them.
commands :: [(Command, String, [Chord])]
commands =
  [ (Act Forward, "Forward", [["KeyW"]])
  , (Act StrafeLeft, "Left", [["KeyA"]])
  , (Act Back, "Back", [["KeyS"]])
  , (Act StrafeRight, "Right", [["KeyD"]])
  , (Act GA, "GA", [["ShiftLeft"], ["ShiftRight"]])
  , (Act Jump, "Jump", [["Space"]])
  , (TapJump, "Tap jump", [["Mouse3"]])
  , (Act Crouch, "Crouch", [["KeyC"]])
  , (Act Beam, "Beam", [["Mouse1"]])
  , (BackToCheckpoint, "Reset to checkpoint", [["KeyR"]])
  , (RestartRun, "Restart run", [["ShiftLeft", "KeyF", "KeyE"], ["ShiftRight", "KeyF", "KeyE"]])
  , (SkipBack, "Previous checkpoint", [["KeyC", "KeyF", "Mouse1"]])
  , (SkipForward, "Next checkpoint", [["KeyC", "KeyF", "Mouse3"]])
  , (ShowWays, "Show or hide the fastest way", [["KeyT"]])
  , (NextWay, "Another way", [["KeyY"]])
  ]

defaultBindings :: Bindings
defaultBindings = [(command, chord) | (command, _, chords) <- commands, chord <- chords]

-- | A command without a binding is saved with no keys, because one that isn't saved at all is
-- newer than the save and gets its default.
toSave, fromSaved :: Bindings -> Bindings
toSave b = b <> nubOrd [(c, []) | (c, _) <- b `missingIn` defaultBindings]
fromSaved b = filter (not . null . snd) b <> b `missingIn` defaultBindings

-- | The second bindings, but only of the commands that aren't in the first.
missingIn :: Bindings -> Bindings -> Bindings
missingIn b = filter ((`notElem` map fst b) . fst)

chordsOf :: Command -> Bindings -> [Chord]
chordsOf c b = [chord | (c', chord) <- b, c' == c]

-- | Adds a binding, unless it's there already.
bind :: Command -> Chord -> Bindings -> Bindings
bind c chord b = b <> [(c, chord) | not (null chord), (c, chord) `notElem` b]

-- | Whether more than one command has this binding.
isShared :: Bindings -> Chord -> Bool
isShared b chord = length (filter ((== sort chord) . sort . snd) b) > 1

-- | The commands with a binding whose keys are all held.
heldCommands :: Bindings -> [Key] -> [Command]
heldCommands b held = nubOrd [c | (c, chord) <- b, all (`elem` held) chord]

chordName :: Chord -> String
chordName = intercalate " + " . map keyName

-- | A command's bindings in few words: no L and R for Shift and the like.
shortNames :: Command -> Bindings -> String
shortNames c b = case nubOrd (map (intercalate " + " . map (withoutSide . keyName)) (chordsOf c b)) of
  [] -> "(no key)"
  names -> intercalate " / " names
  where
    withoutSide = \case
      _side : ' ' : name -> name
      name -> name

keyName :: Key -> String
keyName key = fromMaybe key (asum (lookup key clicks : map (`stripPrefix` key) ["Key", "Digit"] <> map sided ["Shift", "Control", "Alt", "Meta"]))
  where
    clicks = [("Mouse1", "Left click"), ("Mouse2", "Middle click"), ("Mouse3", "Right click")]
    sided name = (\side -> take 1 side <> " " <> name) <$> stripPrefix name key
