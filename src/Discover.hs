module Discover (mkChallengeMap) where

import Advent (Day, Part)
import Core (SomeSolution)
import Data.Bifunctor (Bifunctor (second))
import qualified Data.Map as M
import Run (ChallengeMap)

mkChallengeMap :: [(Day, (Part, SomeSolution))] -> ChallengeMap
mkChallengeMap = M.unionsWith M.union . map (uncurry M.singleton . second (uncurry M.singleton))
