-- | What nearly every module uses, besides relude.
module Mparkour.Prelude (module X, every, lastOr, isBlank, readText, decimals) where

import Data.Char as X (isSpace, isUpper)
import Data.Ix as X (Ix)
import Data.Ix qualified as Ix
import Data.List as X (delete, lookup, partition, (!?), (\\))
import Data.Text qualified as T
import Mparkour.Config as X
import Mparkour.Math as X
import Numeric (showFFloat)

-- | All values of a type.
every :: (Ix a, Bounded a) => [a]
every = Ix.range (minBound, maxBound)

-- | The last of some things, or else this.
lastOr :: a -> [a] -> a
lastOr x = fromMaybe x . viaNonEmpty last

isBlank :: Text -> Bool
isBlank = T.all isSpace

readText :: (Read a) => Text -> Maybe a
readText = readMaybe . toString

-- | A number with so many decimals.
decimals :: Int -> Double -> Text
decimals n x = toText (showFFloat (Just n) x "")
