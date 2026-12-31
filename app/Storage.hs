{-# LANGUAGE MagicHash #-}

-- | The options, and what the game remembers between visits.
module Storage where

import Data.Text qualified as T
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import Mparkour.Bindings (fromSaved, toSave)
import Mparkour.Ghosts (Log (..), tickToText)
import Mparkour.Options
import Text.Read (readsPrec)
import Web

-- | '==', but at once for what wasn't touched: that is the same object in memory. Comparing
-- all the bindings and colours in every frame takes longer than a tick of the sim.
same :: (Eq a) => a -> a -> Bool
same !a !b = isTrue# (reallyUnsafePtrEquality# a b) || a == b

-- | Everything about an option: the name that it is saved under, how to get and set it, and what changes it.
data Option = forall a. (Eq a, Show a, Read a) => Option MisoString (Options -> a) (a -> Options -> Options) (Control a)

-- | What the menu has for an option, with what it says there.
data Control a where
  -- | With its range and its steps.
  Slider :: MisoString -> (Double, Double) -> Double -> Control Double
  -- | On or off, saved as 1 or 0.
  Switch :: MisoString -> Control Int
  -- | Rows that no other option has.
  Special :: Control a

-- | The options of the settings page and of the controls page, in their order there, and these with all others.
settingsOptions, controlsOptions, allOptions :: [Option]
settingsOptions =
  [ Option "fov" (.fov) (\fov o -> o{fov}) (Slider "FOV" (80, 120) 1)
  , Option "volume" (.volume) (\volume o -> o{volume}) (Slider "Volume" (0, 100) 5)
  , switch "frames" "Show frame timing" (.showFrames) (\showFrames o -> o{showFrames})
  , switch "rain" "Rain" (.rain) (\rain o -> o{rain})
  , switch "best" "Race your best run" (.showBest) (\showBest o -> o{showBest})
  , Option "scheme" (.scheme) (\scheme o -> o{scheme}) Special
  ]
controlsOptions =
  [ Option "sensitivity" (.sensitivity) (\sensitivity o -> o{sensitivity}) (Slider "Mouse sensitivity" (0.5, 6) 0.1)
  , switch "toggle-ga" "Toggle GA" (.toggleGa) (\toggleGa o -> o{toggleGa})
  , Option "keys" (toSave . (.bindings)) (\keys o -> o{bindings = fromSaved keys}) Special
  ]
allOptions =
  settingsOptions
    ++ controlsOptions
    ++ [ Option "ways" (fromEnum . (.showWays)) (\ways o -> o{showWays = ways /= 0}) Special
       , Option "own-schemes" (.ownSchemes) (\ownSchemes o -> o{ownSchemes}) Special
       , Option "recipe" (.recipe) (\recipe o -> o{recipe}) Special
       , Option "name" (.playerName) (\playerName o -> o{playerName}) Special
       ]

switch :: MisoString -> MisoString -> (Options -> Bool) -> (Bool -> Options -> Options) -> Option
switch key name isOn turn = Option key (fromEnum . isOn) (turn . (/= 0)) (Switch name)

-- | Some options back to what they are in others.
reset :: [Option] -> Options -> Options -> Options
reset these defaults now = foldl' (\o (Option _ value set _) -> set (value defaults) o) now these

-- | The saved options, and the defaults for those that aren't.
loadOptions :: Options -> IO Options
loadOptions defaults = foldlM (\o (Option k _ set _) -> maybe o (`set` o) <$> load k) defaults (older ++ allOptions)
  where
    -- What saves can have instead.
    older =
      [ Option "settings" (Settings . (.sensitivity)) (\(Settings sensitivity) o -> o{sensitivity}) Special
      , Option "schemes" (\o -> (o.scheme, o.ownSchemes)) (\(scheme, ownSchemes) o -> o{scheme, ownSchemes}) Special
      ]

-- | The mouse sensitivity, saved with what isn't read any more.
newtype Settings = Settings Double
  deriving stock (Eq, Show)

instance Read Settings where
  readsPrec _ s = [(Settings x, "") | Just rest <- [T.stripPrefix "Settings {sensitivity = " (toText s)], (x, _) <- reads (toString rest)]

saveOptions :: Options -> IO ()
saveOptions o = forM_ allOptions $ \(Option k value _ _) -> save k (value o)

-- | What 'save' saved under a name, if it is there and readable. Local storage can be
-- unavailable (private windows, files): then nothing is remembered.
load :: (Read a) => MisoString -> IO (Maybe a)
load k = (readText =<<) <$> loadText k

save :: (Show a) => MisoString -> a -> IO ()
save k = saveText k . show

loadText :: MisoString -> IO (Maybe Text)
loadText k = (fromJSValUnchecked =<< call (jsg "localStorage") "getItem" ["mparkour." <> k]) `orElse` pure Nothing

saveText :: MisoString -> MisoString -> IO ()
saveText k text = call_ (jsg "localStorage") "setItem" ("mparkour." <> k, text) `orElse` pass

-- | A run to save, for 'logFromText': its start, and a line for each tick. Each step of the work adds a line, and the last one has all.
runToText :: Log -> [MisoString]
runToText run = scanl' (\text inputs -> text <> "\n" <> ms (tickToText inputs)) (show run.start) (toList run.inputs)

-- | Whether what is saved is there afterwards.
works :: IO Bool
works = save "works" True >> (== Just True) <$> load "works"
