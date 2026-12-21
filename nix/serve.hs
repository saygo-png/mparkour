{-# LANGUAGE OverloadedStrings #-}

-- | Serves the site on localhost for `nix run`: serve [--dev MAPS] DIRECTORY [PORT]
--
-- With --dev (`nix run .#dev`), maps/ is served from MAPS instead, the maps in
-- the source tree, so a map saved in TrenchBroom is what the game loads next.
-- Maps come with an X-Mparkour-Dev header there, which tells the game to watch
-- its map for changes.
module Main (main) where

import Network.Wai (Application, mapResponseHeaders, pathInfo)
import Network.Wai.Application.Static (defaultFileServerSettings, ssMaxAge, staticApp)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Environment (getArgs)
import WaiAppStatic.Types (MaxAge (NoStore))

main :: IO ()
main = do
  args <- getArgs
  (maps, rest) <- case args of
    "--dev" : dir : rest -> pure (Just dir, rest)
    _ -> pure (Nothing, args)
  (directory, port) <- case rest of
    [directory] -> pure (directory, 8000)
    [directory, port] -> pure (directory, read port)
    _ -> fail "usage: serve [--dev MAPS] DIRECTORY [PORT]"
  putStrLn ("Serving on http://localhost:" <> show port)
  mapM_ (\dir -> putStrLn ("Development: maps from " <> dir <> ", reloaded when they change")) maps
  runSettings (setHost "127.0.0.1" (setPort port defaultSettings)) (maybe id dev maps (files directory))

-- | Static files. no-store, because every file in the Nix store has the same
-- date (1970), so a browser that caches them never notices a new build.
files :: FilePath -> Application
files directory = staticApp (defaultFileServerSettings directory){ssMaxAge = NoStore}

-- | Maps from the source tree, marked as served for development.
dev :: FilePath -> Application -> Application
dev maps site req respond = case pathInfo req of
  "maps" : path -> files maps req{pathInfo = path} (respond . mapResponseHeaders (("X-Mparkour-Dev", "1") :))
  _ -> site req respond
