{-# LANGUAGE OverloadedStrings #-}

-- | What the game remembers between visits: settings, keys and best times per map.
module Storage (
  Settings (..),
  loadSettings,
  saveSettings,
  loadBest,
  saveBest,
  loadFlag,
  saveFlag,
  loadBindings,
  saveBindings,
) where

import Data.Maybe (fromMaybe)
import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.String (MisoString, fromMisoString, ms)
import Mparkour.Bindings (Bindings, defaultBindings)
import Mparkour.Level (GaCurve)
import Text.Read (readMaybe)
import Web qualified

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

saveSettings :: Settings -> IO ()
saveSettings = setItem "mparkour.settings" . ms . show

loadBest :: MisoString -> IO (Maybe Double)
loadBest name = (readMaybe . fromMisoString =<<) <$> getItem (bestKey name)

saveBest :: MisoString -> Double -> IO ()
saveBest name = setItem (bestKey name) . ms . show

-- | An on/off setting, by name, and what it is until it's saved.
loadFlag :: MisoString -> Bool -> IO Bool
loadFlag name unsaved = maybe unsaved (== "1") <$> getItem ("mparkour." <> name)

saveFlag :: MisoString -> Bool -> IO ()
saveFlag name on = setItem ("mparkour." <> name) (if on then "1" else "0")

loadBindings :: IO Bindings
loadBindings = fromMaybe defaultBindings . (readMaybe . fromMisoString =<<) <$> getItem "mparkour.keys"

saveBindings :: Bindings -> IO ()
saveBindings = setItem "mparkour.keys" . ms . show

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
