{-# LANGUAGE NoImplicitPrelude #-}

-- | Removes blank lines at the end of the files it is given.
-- Writes only the files it changes, as treefmt tells changed files by their modification time.
module Main (main) where

import qualified Data.ByteString.Char8 as B
import Relude

main :: IO ()
main = do
  files <- getArgs
  forM_ files $ \file -> do
    contents <- readFileBS file
    let trimmed = trimNewlines contents
    unless (trimmed == contents) $ writeFileBS file trimmed

-- | Drops the newlines at the end, then puts one back if there were any.
trimNewlines :: ByteString -> ByteString
trimNewlines contents
  | B.null text || text == contents = text
  | otherwise = B.snoc text '\n'
  where
    text = B.dropWhileEnd (== '\n') contents
