{-# LANGUAGE MagicHash #-}

-- | The options, and what the game remembers between visits.
module Storage where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.List (scanl')
import Data.Sequence qualified as Seq
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import Mparkour.Bindings (Bindings, defaultBindings, fromSaved, toSave)
import Mparkour.Ghosts (Log (..), tickFromText, tickToText)
import Mparkour.Procedural (Recipe, defaultRecipe)
import Mparkour.Scheme (Scheme, builtIn, defaultScheme)
import Web

data Options = Options
  { sensitivity :: Double
  , fov :: Double
  -- ^ In degrees, as in Overwatch: how wide a 16:9 window sees.
  , volume :: Double
  -- ^ From 0 to 100.
  , showFrames :: Bool
  , rain :: Bool
  , showBest :: Bool
  -- ^ The best run on the map, as a ghost.
  , showWays :: Bool
  -- ^ The ways to the next checkpoint.
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , bindings :: Bindings
  , playerName :: String
  -- ^ For the others in a room, at most 'maxNameLength' long.
  , recipe :: Recipe
  -- ^ For procedural maps.
  , scheme :: String
  -- ^ By name, from the ones that come with the game and the player's own.
  , ownSchemes :: [(String, Scheme)]
  }
  deriving stock (Eq)

maxNameLength :: Int
maxNameLength = 16

-- | '==', but at once for what wasn't touched: that is the same object in memory. Comparing
-- all the bindings and colours in every frame takes longer than a tick of the sim.
same :: (Eq a) => a -> a -> Bool
same !a !b = isTrue# (reallyUnsafePtrEquality# a b) || a == b

-- | What everything is until the player sets it, and after a reset, on a phone or not.
defaultOptions :: Bool -> Options
defaultOptions phone =
  Options
    { sensitivity = 2.2
    , fov = 103
    , volume = 50
    , showFrames = False
    , rain = True
    , showBest = True
    , showWays = False
    , toggleGa = phone
    , bindings = defaultBindings
    , playerName = "Player"
    , recipe = defaultRecipe
    , scheme = defaultScheme
    , ownSchemes = []
    }

-- | The colorscheme in use.
schemeOf :: Options -> Scheme
schemeOf o = fromMaybe (concat (lookup defaultScheme builtIn)) (lookup o.scheme (builtIn ++ o.ownSchemes))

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
    ++ [ Option "ways" (fromEnum . (.showWays)) (\on o -> o{showWays = on /= 0}) Special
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
loadOptions defaults = foldM (\o (Option k _ set _) -> maybe o (`set` o) <$> load k) defaults (older ++ allOptions)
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
  readsPrec _ s = [(Settings x, "") | Just rest <- [stripPrefix "Settings {sensitivity = " s], (x, _) <- reads rest]

saveOptions :: Options -> IO ()
saveOptions o = forM_ allOptions $ \(Option k value _ _) -> save k (value o)

-- | What 'save' saved under a name, if it is there and readable. Local storage can be
-- unavailable (private windows, files): then nothing is remembered.
load :: (Read a) => MisoString -> IO (Maybe a)
load k = (readMaybe . fromMisoString =<<) <$> loadText k

save :: (Show a) => MisoString -> a -> IO ()
save k = saveText k . ms . show

loadText :: MisoString -> IO (Maybe MisoString)
loadText k = (fromJSValUnchecked =<< call (jsg "localStorage") "getItem" ["mparkour." <> k]) `orElse` pure Nothing

saveText :: MisoString -> MisoString -> IO ()
saveText k text = call_ (jsg "localStorage") "setItem" ("mparkour." <> k, text) `orElse` pure ()

-- | A run to save: its start, and a line for each tick. Each step of the work adds a line, and the last one has all.
runToText :: Log -> [MisoString]
runToText run = scanl' (\text inputs -> text <> "\n" <> ms (tickToText inputs)) (ms (show run.start)) (toList run.inputs)

-- | A saved run. Its ticks are only read when they are played, as all of them take long.
runFromText :: MisoString -> Maybe Log
runFromText text = do
  (start, ticks) <- uncons (lines (fromMisoString text))
  (`Log` Seq.fromList (map tickFromText ticks)) <$> readMaybe start

-- | Whether what is saved is there afterwards.
works :: IO Bool
works = save "works" True >> (== Just True) <$> load "works"
