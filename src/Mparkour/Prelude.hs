-- | What nearly every module uses.
module Mparkour.Prelude (module X, every) where

import Control.Applicative as X ((<|>))
import Control.Monad as X (forM, forM_, guard, mfilter, unless, void, when, zipWithM, zipWithM_)
import Data.Char as X (isSpace, isUpper, toLower, toUpper)
import Data.Containers.ListUtils as X (nubOrd)
import Data.Ix as X (Ix)
import Data.Ix qualified as Ix
import Data.List as X (delete, find, intercalate, isPrefixOf, isSuffixOf, partition, sort, sortOn, stripPrefix, tails, uncons, unfoldr, (!?), (\\))
import Data.Maybe as X (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Ord as X (Down (..))
import Data.Set as X (Set)
import Mparkour.Config as X
import Mparkour.Math as X
import Text.Printf as X (printf)
import Text.Read as X (readMaybe)

-- | All values of a type.
every :: (Ix a, Bounded a) => [a]
every = Ix.range (minBound, maxBound)
