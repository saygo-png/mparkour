{-# LANGUAGE OverloadedStrings #-}

-- | What the game remembers between visits: settings and best times per map.
module Storage (
  Settings (..),
  loadSettings,
  saveSettings,
  loadBest,
  saveBest,
) where

import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.String (MisoString, fromMisoString, ms)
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
loadSettings = (readMaybe . unwords . withoutPriority . words . fromMisoString =<<) <$> getItem "mparkour.settings"
  where
    -- Settings saved before the GA target priority was removed still have it.
    withoutPriority = \case
      "priority" : "=" : _ : rest -> rest
      w : rest -> w : withoutPriority rest
      [] -> []

saveSettings :: Settings -> IO ()
saveSettings = setItem "mparkour.settings" . ms . show

loadBest :: MisoString -> IO (Maybe Double)
loadBest name = (readMaybe . fromMisoString =<<) <$> getItem (bestKey name)

saveBest :: MisoString -> Double -> IO ()
saveBest name = setItem (bestKey name) . ms . show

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
