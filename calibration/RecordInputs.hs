{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StrictData #-}

-- | Records the keys and mouse of a Mercy player into a text file, on Linux.
--
-- It reads every input device directly (/dev/input), so it sees them while Overwatch has
-- the focus. Every key is recorded, so don't type passwords while it runs.
module Main (main) where

import Control.Concurrent (Chan, forkIO, newChan, readChan, writeChan)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, when)
import Data.Either (partitionEithers)
import Data.Int (Int32, Int64)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16)
import Foreign (Ptr, allocaBytes, peekByteOff)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
import Text.Printf (hPrintf, printf)

-- | One event as the kernel reports it.
data Raw = Raw
  { micros :: Int64
  -- ^ Since 1970.
  , kind :: Word16
  , code :: Word16
  , value :: Int32
  }

-- | Names for the common keys, by their Linux event codes. The others are written as their code.
names :: Map Word16 String
names =
  Map.fromList
    [ (17, "W")
    , (30, "A")
    , (31, "S")
    , (32, "D")
    , (57, "Space")
    , (42, "LShift")
    , (54, "RShift")
    , (29, "LCtrl")
    , (97, "RCtrl")
    , (56, "LAlt")
    , (100, "RAlt")
    , (15, "Tab")
    , (58, "CapsLock")
    , (1, "Esc")
    , (28, "Enter")
    , (26, "LeftBracket")
    , (27, "RightBracket")
    , (103, "Up")
    , (108, "Down")
    , (105, "Left")
    , (106, "Right")
    , (2, "1")
    , (3, "2")
    , (4, "3")
    , (5, "4")
    , (6, "5")
    , (16, "Q")
    , (18, "E")
    , (19, "R")
    , (20, "T")
    , (33, "F")
    , (34, "G")
    , (44, "Z")
    , (45, "X")
    , (46, "C")
    , (47, "V")
    , (48, "B")
    , (0x110, "MouseLeft")
    , (0x111, "MouseRight")
    , (0x112, "MouseMiddle")
    , (0x113, "Mouse4")
    , (0x114, "Mouse5")
    ]

main :: IO ()
main = do
  args <- getArgs
  devices <- filter ("event" `isPrefixOf`) <$> listDirectory "/dev/input"
  (failed, opened) <- partitionEithers <$> mapM open devices
  when (null opened) $
    die ("Can't read any keyboard or mouse. Run this with sudo.\n" <> unlines (map show failed))
  events <- newChan
  forM_ opened $ \h -> forkIO (readEvents h events)
  startedAt <- round <$> getPOSIXTime
  let path = case args of
        [p] -> p
        _ -> printf "inputs-%d.txt" (startedAt :: Int)
  withFile path WriteMode $ \out -> do
    hSetBuffering out LineBuffering
    hPutStrLn out "# milliseconds since 1970 | what happened"
    printf "Recording %d devices to %s. Press Ctrl+C to stop.\n" (length opened) path
    readChan events >>= record out events Map.empty (0, 0)
  where
    open path = try @IOException (openBinaryFile ("/dev/input/" <> path) ReadMode)

-- | Passes on a device's events until it is unplugged.
readEvents :: Handle -> Chan Raw -> IO ()
readEvents h events = allocaBytes size loop
  where
    -- struct input_event on 64-bit Linux.
    size = 24
    loop :: Ptr () -> IO ()
    loop p = do
      got <- try @IOException (hGetBuf h p size)
      when (got == Right size) $ do
        seconds <- peekByteOff p 0
        rest <- peekByteOff p 8
        raw <- Raw (seconds * 1000000 + rest) <$> peekByteOff p 16 <*> peekByteOff p 18 <*> peekByteOff p 20
        writeChan events raw
        loop p

-- | Writes the events down, given when each held key went down and the mouse
-- movement of the report in progress.
record :: Handle -> Chan Raw -> Map Word16 Int64 -> (Int32, Int32) -> Raw -> IO ()
record out events = go
  where
    next down moved = readChan events >>= go down moved
    name key = Map.findWithDefault ("Key" <> show key) key names
    line :: Raw -> String -> IO ()
    line e = hPrintf out "%.3f %s\n" (millis e.micros)
    go down moved@(dx, dy) e = case (e.kind, e.code, e.value) of
      (1, key, 1) -> do
        line e (name key <> " press")
        next (Map.insert key e.micros down) moved
      (1, key, 0) -> do
        line e (name key <> " release" <> maybe "" (printf " held %.3f" . millis . (e.micros -)) (Map.lookup key down))
        next (Map.delete key down) moved
      (2, 0, x) -> next down (dx + x, dy)
      (2, 1, y) -> next down (dx, dy + y)
      (2, 8, notches) -> do
        line e (printf "%s %d" (if notches < 0 then "WheelDown" else "WheelUp") (abs notches))
        next down moved
      -- The end of a report.
      (0, 0, _) -> do
        unless (moved == (0, 0)) $ line e (printf "Mouse %d %d" dx dy)
        next down (0, 0)
      _ -> next down moved

millis :: Int64 -> Double
millis t = fromIntegral t / 1000
