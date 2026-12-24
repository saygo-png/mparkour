{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the game remembers between visits: settings, keys, colorschemes, each map's runs, and the best infinite run.
module Storage (
  Options (..),
  defaultOptions,
  schemeOf,
  same,
  loadOptions,
  saveOptions,
  loadBest,
  saveBest,
  loadRuns,
  saveRuns,
) where

import Data.Maybe (fromMaybe, maybeToList)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings (Bindings, defaultBindings)
import Mparkour.Level (GaCurve, defaultGaCurve)
import Mparkour.Scheme (Scheme, builtIn, defaultScheme)
import Text.Read (readMaybe)
import Web qualified

-- | What the player can set in the menu.
data Options = Options
  { sensitivity :: Double
  , volume :: Double
  -- ^ From 0 to 100.
  , showFrames :: Bool
  , noise :: Bool
  , rain :: Bool
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , bindings :: Bindings
  , curve :: GaCurve
  , scheme :: String
  -- ^ By name, from the ones that come with the game and the player's own.
  , ownSchemes :: [(String, Scheme)]
  }
  deriving stock (Eq)

-- | '==', but at once for options that weren't touched: those are the same object in memory.
-- Comparing all the bindings and colours in every frame takes longer than a tick of the sim.
same :: Options -> Options -> Bool
same a b = isTrue# (reallyUnsafePtrEquality# a b) || a == b

-- | What everything is until the player sets it, and after a reset, on a phone or not.
defaultOptions :: Bool -> Options
defaultOptions phone =
  Options
    { sensitivity = 2.2
    , volume = 50
    , showFrames = False
    , noise = False
    , rain = True
    , toggleGa = phone
    , bindings = defaultBindings
    , curve = defaultGaCurve
    , scheme = defaultScheme
    , ownSchemes = []
    }

-- | The colorscheme in use.
schemeOf :: Options -> Scheme
schemeOf o = fromMaybe (concat (lookup defaultScheme builtIn)) (lookup o.scheme (builtIn ++ o.ownSchemes))

-- | The saved options, and the defaults for those that aren't.
loadOptions :: Options -> IO Options
loadOptions defaults = do
  settings <- fromMaybe (Settings defaults.sensitivity defaults.curve) <$> loadShown "mparkour.settings"
  volume <- fromMaybe defaults.volume <$> loadShown "mparkour.volume"
  showFrames <- loadFlag "frames" defaults.showFrames
  noise <- loadFlag "noise" defaults.noise
  rain <- loadFlag "rain" defaults.rain
  toggleGa <- loadFlag "toggle-ga" defaults.toggleGa
  bindings <- fromMaybe defaults.bindings <$> loadShown "mparkour.keys"
  (scheme, ownSchemes) <- fromMaybe (defaults.scheme, defaults.ownSchemes) <$> loadShown "mparkour.schemes"
  pure Options{sensitivity = settings.sensitivity, curve = settings.curve, volume, showFrames, noise, rain, toggleGa, bindings, scheme, ownSchemes}

saveOptions :: Options -> IO ()
saveOptions o = do
  saveShown "mparkour.settings" (Settings o.sensitivity o.curve)
  saveShown "mparkour.volume" o.volume
  saveFlag "frames" o.showFrames
  saveFlag "noise" o.noise
  saveFlag "rain" o.rain
  saveFlag "toggle-ga" o.toggleGa
  saveShown "mparkour.keys" o.bindings
  saveShown "mparkour.schemes" (o.scheme, o.ownSchemes)

-- | The options that are saved together. Its names are in the saved text.
data Settings = Settings
  { sensitivity :: Double
  , curve :: GaCurve
  }
  deriving stock (Show, Read)

-- | The most checkpoints reached in an infinite run.
loadBest :: IO (Maybe Int)
loadBest = loadShown (bestKey "infinite")

saveBest :: Int -> IO ()
saveBest = saveShown (bestKey "infinite")

-- | The times of a map's completed runs in seconds, newest first. Older versions of the
-- game saved only the best one.
loadRuns :: MisoString -> IO [Double]
loadRuns file = maybe (maybeToList <$> loadShown (bestKey file)) pure =<< loadShown (runsKey file)

saveRuns :: MisoString -> [Double] -> IO ()
saveRuns = saveShown . runsKey

-- | An on/off setting, by name, and what it is until it's saved.
loadFlag :: MisoString -> Bool -> IO Bool
loadFlag name unsaved = maybe unsaved (== "1") <$> getItem ("mparkour." <> name)

saveFlag :: MisoString -> Bool -> IO ()
saveFlag name on = setItem ("mparkour." <> name) (if on then "1" else "0")

bestKey :: MisoString -> MisoString
bestKey name = "mparkour.best." <> name

runsKey :: MisoString -> MisoString
runsKey file = "mparkour.runs." <> file

-- | What 'saveShown' saved, if it is there and readable.
loadShown :: (Read a) => MisoString -> IO (Maybe a)
loadShown k = (readMaybe . fromMisoString =<<) <$> getItem k

saveShown :: (Show a) => MisoString -> a -> IO ()
saveShown k = setItem k . ms . show

-- | Local storage can be unavailable (private windows, files): then nothing is remembered.
getItem :: MisoString -> IO (Maybe MisoString)
getItem k = (`Web.orElse` pure Nothing) $ do
  storage <- jsg "localStorage"
  fromJSValUnchecked =<< Web.call storage "getItem" [k]

setItem :: MisoString -> MisoString -> IO ()
setItem k v = (`Web.orElse` pure ()) $ do
  storage <- jsg "localStorage"
  Web.call_ storage "setItem" (k, v)
