-- | Which keys do what, and what the player does with them.
module Mparkour.Bindings where

import Data.Text qualified as T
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
type Key = Text

-- | Keys held together, in the order they were pressed.
type Chord = [Key]

-- | A command can be here any number of times.
type Bindings = [(Command, Chord)]

-- | What the menu calls each command, in its order, and the keys that it has until the player changes them.
commands :: [(Command, Text, [Chord])]
commands =
  [ (Act Forward, "Forward", [["KeyW"]])
  , (Act StrafeLeft, "Left", [["KeyA"]])
  , (Act Back, "Back", [["KeyS"]])
  , (Act StrafeRight, "Right", [["KeyD"]])
  , (Act GA, "GA", [["ShiftLeft"]])
  , (Act Jump, "Jump", [["Space"]])
  , (TapJump, "Tap jump", [["Mouse3"]])
  , (Act Crouch, "Crouch", [["KeyC"], ["BracketLeft"]])
  , (Act Beam, "Beam", [["Mouse1"]])
  , (BackToCheckpoint, "Reset to checkpoint", [["KeyR"]])
  , (RestartRun, "Restart run", [["ShiftLeft", "KeyF", "KeyE"], ["KeyF", "KeyE"]])
  , (SkipBack, "Previous checkpoint", [["KeyC", "KeyF", "Mouse1"], ["KeyF", "Mouse1"]])
  , (SkipForward, "Next checkpoint", [["KeyC", "KeyF", "Mouse3"], ["KeyF", "Mouse3"]])
  , (ShowWays, "Show or hide the fastest way", [["KeyT"]])
  , (NextWay, "Another way", [["KeyY"]])
  ]

defaultBindings :: Bindings
defaultBindings = [(command, chord) | (command, _, chords) <- commands, chord <- chords]

-- | A command without a binding is saved with no keys, because one that isn't saved at all is
-- newer than the save and gets its default.
toSave, fromSaved :: Bindings -> Bindings
toSave b = b <> ordNub [(c, []) | (c, _) <- b `missingIn` defaultBindings]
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
heldCommands b held = ordNub [c | (c, chord) <- b, all (`elem` held) chord]

chordName :: Chord -> Text
chordName = T.intercalate " + " . map keyName

-- | A command's bindings in few words: no L and R for Shift and the like.
shortNames :: Command -> Bindings -> Text
shortNames c b = case ordNub (map (T.intercalate " + " . map (withoutSide . keyName)) (chordsOf c b)) of
  [] -> "(no key)"
  names -> T.intercalate " / " names
  where
    withoutSide name = if T.take 1 (T.drop 1 name) == " " then T.drop 2 name else name

keyName :: Key -> Text
keyName key = fromMaybe key (asum (lookup key named : map (`T.stripPrefix` key) ["Key", "Digit"] <> map sided ["Shift", "Control", "Alt", "Meta"]))
  where
    named = [("Mouse1", "Left click"), ("Mouse2", "Middle click"), ("Mouse3", "Right click"), ("BracketLeft", "[")]
    sided name = (\side -> T.take 1 side <> " " <> name) <$> T.stripPrefix name key

-- * What the player does

data RawKind
  = -- | Looked somewhere else.
    Looked
  | -- | A command's binding or touch button went down or up.
    Commanded Command Bool
  | LockChanged Bool
  | -- | The keys pressed for a new binding; none when cancelled with Escape.
    Captured Chord
  deriving stock (Eq, Show)

-- | An input event: time (ms, the page's clock), what happened, and the look direction.
data Raw = Raw {rawTime :: Double, rawKind :: RawKind, rawYaw :: Double, rawPitch :: Double}
  deriving stock (Eq, Show)
