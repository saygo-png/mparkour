{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Serves the site on localhost for `nix run`: serve [--dev MAPS] DIRECTORY [PORT]
--
-- With --dev (`nix run .#dev`), maps/ is served from the source tree MAPS, with
-- an X-Mparkour-Dev header that tells the game to watch for changes.
module Main (main) where

import Data.Text (isSuffixOf)
import Network.Wai (Application, mapResponseHeaders, pathInfo)
import Network.Wai.Application.Static (defaultFileServerSettings, ssMaxAge, staticApp)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import Relude
import WaiAppStatic.Types (MaxAge (NoStore))

main :: IO ()
main = do
  args <- getArgs
  (maps, rest) <- case args of
    "--dev" : dir : rest -> pure (Just dir, rest)
    _ -> pure (Nothing, args)
  (directory, port) <- case rest of
    [directory] -> pure (directory, 8000)
    [directory, port] | Just number <- readMaybe port -> pure (directory, number)
    _ -> die "usage: serve [--dev MAPS] DIRECTORY [PORT]"
  putStrLn ("Serving on http://localhost:" <> show port)
  mapM_ (\dir -> putStrLn ("Development: maps from " <> dir <> ", reloaded when they change")) maps
  runSettings (setHost "127.0.0.1" (setPort port defaultSettings)) (maybe id dev maps (files directory))

-- | Static files, no-store (Nix store files all share the 1970 date).
files :: FilePath -> Application
files directory = staticApp (defaultFileServerSettings directory){ssMaxAge = NoStore}

-- | Maps from the source tree, marked as served for development. Their list
-- is the site's.
dev :: FilePath -> Application -> Application
dev maps site req respond = case pathInfo req of
  "maps" : path | all (".map" `isSuffixOf`) path -> files maps req{pathInfo = path} (respond . mapResponseHeaders (("X-Mparkour-Dev", "1") :))
  _ -> site req respond
