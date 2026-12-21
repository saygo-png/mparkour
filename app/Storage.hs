{-# LANGUAGE OverloadedStrings #-}

-- | What the game remembers between page loads, in the browser's local
-- storage: the settings, and the best time of each map.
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
import Mparkour.Sim (TargetPriority)
import Text.Read (readMaybe)
import Web qualified

-- | What the pause menu changes.
data Settings = Settings
  { sensitivity :: Double
  , priority :: TargetPriority
  , curve :: GaCurve
  }
  deriving stock (Show, Read)

-- | The stored settings; nothing if there are none, or they can't be read
-- (say, after the settings changed shape).
loadSettings :: IO (Maybe Settings)
loadSettings = (readMaybe . fromMisoString =<<) <$> getItem "mparkour.settings"

saveSettings :: Settings -> IO ()
saveSettings = setItem "mparkour.settings" . ms . show

-- | The best time in seconds on a map, by the map's name.
loadBest :: MisoString -> IO (Maybe Double)
loadBest name = (readMaybe . fromMisoString =<<) <$> getItem (bestKey name)

saveBest :: MisoString -> Double -> IO ()
saveBest name = setItem (bestKey name) . ms . show

bestKey :: MisoString -> MisoString
bestKey name = "mparkour.best." <> name

-- | Local storage is missing or full in some browsers (private windows,
-- files): then nothing is remembered, and the game goes on.
getItem :: MisoString -> IO (Maybe MisoString)
getItem k = (`Web.orElse` pure Nothing) $ do
  storage <- jsg "localStorage"
  fromJSValUnchecked =<< Web.call storage "getItem" [k]

setItem :: MisoString -> MisoString -> IO ()
setItem k v = (`Web.orElse` pure ()) $ do
  storage <- jsg "localStorage"
  Web.call_ storage "setItem" (k, v)
