module Discover (mkChallengeMap, solutionList) where

import Advent (Day, Part (Part1), mkDay_)
import Core (SomeSolution)
import Data.Bifunctor (Bifunctor (second))
import qualified Data.Map as M
import qualified Language.Haskell.TH as TH
import Run (ChallengeMap)

mkChallengeMap :: [(Day, (Part, SomeSolution))] -> ChallengeMap
mkChallengeMap = M.unionsWith M.union . map (uncurry M.singleton . second (uncurry M.singleton))

solutionList :: TH.Code TH.Q [(Day, (Part, SomeSolution))]
solutionList = [||[(mkDay_ 1, (Part1, undefined))]||]
