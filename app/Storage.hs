{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the game remembers between visits: settings, keys, colorschemes and best times per map.
module Storage (
  Options (..),
  defaultOptions,
  loadOptions,
  saveOptions,
  loadBest,
  saveBest,
) where

import Data.Maybe (fromMaybe)
import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings (Bindings, defaultBindings)
import Mparkour.Level (GaCurve, defaultGaCurve)
import Mparkour.Scheme (Scheme, defaultScheme)
import Text.Read (readMaybe)
import Web qualified

-- | What the player can set in the menu.
data Options = Options
  { sensitivity :: Double
  , showFrames :: Bool
  , noise :: Bool
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , bindings :: Bindings
  , curve :: GaCurve
  , scheme :: String
  -- ^ By name, from the ones that come with the game and the player's own.
  , ownSchemes :: [(String, Scheme)]
  }
  deriving stock (Eq)

-- | What everything is until the player sets it, and after a reset, on a phone or not.
defaultOptions :: Bool -> Options
defaultOptions phone =
  Options
    { sensitivity = 2.2
    , showFrames = False
    , noise = False
    , toggleGa = phone
    , bindings = defaultBindings
    , curve = defaultGaCurve
    , scheme = defaultScheme
    , ownSchemes = []
    }

-- | The saved options, and the defaults for those that aren't.
loadOptions :: Options -> IO Options
loadOptions defaults = do
  settings <- fromMaybe (Settings defaults.sensitivity defaults.curve) <$> loadSettings
  showFrames <- loadFlag "frames" defaults.showFrames
  noise <- loadFlag "noise" defaults.noise
  toggleGa <- loadFlag "toggle-ga" defaults.toggleGa
  bindings <- fromMaybe defaults.bindings . (readMaybe . fromMisoString =<<) <$> getItem "mparkour.keys"
  (scheme, ownSchemes) <- fromMaybe (defaults.scheme, defaults.ownSchemes) . (readMaybe . fromMisoString =<<) <$> getItem "mparkour.schemes"
  pure Options{sensitivity = settings.sensitivity, curve = settings.curve, showFrames, noise, toggleGa, bindings, scheme, ownSchemes}

saveOptions :: Options -> IO ()
saveOptions o = do
  setItem "mparkour.settings" (ms (show (Settings o.sensitivity o.curve)))
  saveFlag "frames" o.showFrames
  saveFlag "noise" o.noise
  saveFlag "toggle-ga" o.toggleGa
  setItem "mparkour.keys" (ms (show o.bindings))
  setItem "mparkour.schemes" (ms (show (o.scheme, o.ownSchemes)))

-- | The options that are saved together. Its names are in the saved text.
data Settings = Settings
  { sensitivity :: Double
  , curve :: GaCurve
  }
  deriving stock (Show, Read)

-- | The stored settings, if present and readable.
loadSettings :: IO (Maybe Settings)
loadSettings = (readMaybe . unwords . withoutRemoved . words . fromMisoString =<<) <$> getItem "mparkour.settings"
  where
    -- Settings saved by older versions still have fields that are gone now.
    withoutRemoved = \case
      field : "=" : _ : rest | field `elem` ["priority", "gcEndWindow", "gcEndBlend"] -> withoutRemoved rest
      w : rest -> w : withoutRemoved rest
      [] -> []

loadBest :: MisoString -> IO (Maybe Double)
loadBest name = (readMaybe . fromMisoString =<<) <$> getItem (bestKey name)

saveBest :: MisoString -> Double -> IO ()
saveBest name = setItem (bestKey name) . ms . show

-- | An on/off setting, by name, and what it is until it's saved.
loadFlag :: MisoString -> Bool -> IO Bool
loadFlag name unsaved = maybe unsaved (== "1") <$> getItem ("mparkour." <> name)

saveFlag :: MisoString -> Bool -> IO ()
saveFlag name on = setItem ("mparkour." <> name) (if on then "1" else "0")

bestKey :: MisoString -> MisoString
bestKey name = "mparkour.best." <> name

-- | Local storage can be unavailable (private windows, files): then nothing is remembered.
getItem :: MisoString -> IO (Maybe MisoString)
getItem k = (`Web.orElse` pure Nothing) $ do
  storage <- jsg "localStorage"
  fromJSValUnchecked =<< Web.call storage "getItem" [k]

setItem :: MisoString -> MisoString -> IO ()
setItem k v = (`Web.orElse` pure ()) $ do
  storage <- jsg "localStorage"
  Web.call_ storage "setItem" (k, v)
