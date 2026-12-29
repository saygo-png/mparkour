{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The options, and what the game remembers between visits.
module Storage (
  Options (..),
  defaultOptions,
  schemeOf,
  Switch (..),
  switches,
  gaSwitch,
  same,
  loadOptions,
  saveOptions,
  load,
  save,
  works,
) where

import Control.Monad (foldM, forM_)
import Data.Maybe (fromMaybe)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings (Bindings, defaultBindings, fromSaved, toSave)
import Mparkour.Level (GaCurve, defaultGaCurve)
import Mparkour.Procedural (Recipe, defaultRecipe)
import Mparkour.Scheme (Scheme, builtIn, defaultScheme)
import Text.Read (readMaybe)
import Web qualified

data Options = Options
  { sensitivity :: Double
  , fov :: Double
  -- ^ In degrees, as in Overwatch: how wide a 16:9 window sees.
  , volume :: Double
  -- ^ From 0 to 100.
  , showFrames :: Bool
  , noise :: Bool
  , rain :: Bool
  , showWays :: Bool
  -- ^ The ways to the next checkpoint.
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , bindings :: Bindings
  , curve :: GaCurve
  , playerName :: String
  -- ^ For the others in a room.
  , recipe :: Recipe
  -- ^ For procedural maps.
  , scheme :: String
  -- ^ By name, from the ones that come with the game and the player's own.
  , ownSchemes :: [(String, Scheme)]
  }
  deriving stock (Eq)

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
    , noise = False
    , rain = True
    , showWays = False
    , toggleGa = phone
    , bindings = defaultBindings
    , curve = defaultGaCurve
    , playerName = "Player"
    , recipe = defaultRecipe
    , scheme = defaultScheme
    , ownSchemes = []
    }

-- | The colorscheme in use.
schemeOf :: Options -> Scheme
schemeOf o = fromMaybe (concat (lookup defaultScheme builtIn)) (lookup o.scheme (builtIn ++ o.ownSchemes))

-- | An on/off option: what it is saved as, what the menu calls it, and how to get and set it.
data Switch = Switch
  { key :: MisoString
  , label :: MisoString
  , isOn :: Options -> Bool
  , turn :: Bool -> Options -> Options
  }

switches :: [Switch]
switches =
  [ Switch "frames" "Show frame timing" (.showFrames) (\showFrames o -> o{showFrames})
  , Switch "noise" "Noise effects" (.noise) (\noise o -> o{noise})
  , Switch "rain" "Rain" (.rain) (\rain o -> o{rain})
  , Switch "ways" "Show the fastest way" (.showWays) (\showWays o -> o{showWays})
  ]

-- | This one is with the controls instead of the settings.
gaSwitch :: Switch
gaSwitch = Switch "toggle-ga" "Toggle GA" (.toggleGa) (\toggleGa o -> o{toggleGa})

-- | What is saved under one key, and how to get and set it.
data Saved = forall a. (Show a, Read a) => Saved MisoString (Options -> a) (a -> Options -> Options)

saved :: [Saved]
saved =
  [ Saved "settings" (\o -> Settings o.sensitivity o.curve) (\(Settings sensitivity curve) o -> o{sensitivity, curve, volume = o.volume})
  , Saved "fov" (.fov) (\fov o -> o{fov})
  , Saved "volume" (.volume) (\volume o -> o{volume})
  , Saved "recipe" (.recipe) (\recipe o -> o{recipe})
  , Saved "name" (.playerName) (\playerName o -> o{playerName})
  , Saved "keys" (toSave . (.bindings)) (\keys o -> o{bindings = fromSaved keys})
  , Saved "schemes" (\o -> (o.scheme, o.ownSchemes)) (\(scheme, ownSchemes) o -> o{scheme, ownSchemes})
  ]
    ++ [Saved s.key (fromEnum . s.isOn) (s.turn . (/= 0)) | s <- gaSwitch : switches]

-- | The options that are saved together, with these names.
data Settings = Settings {sensitivity :: Double, curve :: GaCurve}
  deriving stock (Show, Read)

-- | The saved options, and the defaults for those that aren't.
loadOptions :: Options -> IO Options
loadOptions defaults = foldM (\o (Saved k _ set) -> maybe o (`set` o) <$> load k) defaults saved

saveOptions :: Options -> IO ()
saveOptions o = forM_ saved $ \(Saved k get _) -> save k (get o)

-- | What 'save' saved under a name, if it is there and readable. Local storage can be
-- unavailable (private windows, files): then nothing is remembered.
load :: (Read a) => MisoString -> IO (Maybe a)
load k = do
  found <- (fromJSValUnchecked =<< Web.call (jsg "localStorage") "getItem" ["mparkour." <> k]) `Web.orElse` pure Nothing
  pure (readMaybe . fromMisoString =<< found)

save :: (Show a) => MisoString -> a -> IO ()
save k v = Web.call_ (jsg "localStorage") "setItem" ("mparkour." <> k, ms (show v)) `Web.orElse` pure ()

-- | Whether what is saved is there afterwards.
works :: IO Bool
works = save "works" True >> (== Just True) <$> load "works"
