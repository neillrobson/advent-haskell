module Util.DynoMap (DynoMap, lookupDyno, lookupDynoWith, dyno, dyno_) where

import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)

-- Eventually we might make this a dependent sum. For now, the focus is just
-- passing implicit (dynamically-bound) parameters to solutions.

type DynoMap = Map String Int

lookupDyno :: String -> DynoMap -> Maybe Int
lookupDyno = M.lookup

lookupDynoWith :: String -> Int -> DynoMap -> Int
lookupDynoWith k d = fromMaybe d . lookupDyno k

dyno :: (?dyno :: DynoMap) => String -> Maybe Int
dyno = (`lookupDyno` ?dyno)

dyno_ :: (?dyno :: DynoMap) => String -> Int -> Int
dyno_ k d = lookupDynoWith k d ?dyno
