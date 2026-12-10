{-# LANGUAGE DeriveLift #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Discover (ChallengeSpec (..), ChallengeMap, lookupSolution, mkChallengeMap, solutionList) where

import Advent (Day, Part (..), dayInt, mkDay_, partChar)
import Control.Monad ((>=>))
import Core (SomeSolution (MkSomeSol))
import Data.Bifunctor (Bifunctor (second))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (catMaybes)
import Data.Traversable (for)
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Syntax as TH
import Text.Printf (printf)

data ChallengeSpec = CS
  { _csDay :: Day,
    _csPart :: Part
  }

type ChallengeMap = Map Day (Map Part SomeSolution)

lookupSolution :: ChallengeSpec -> ChallengeMap -> Maybe SomeSolution
lookupSolution CS {..} = M.lookup _csDay >=> M.lookup _csPart

--------------------------------------------------------------------------------

{- Orphan instances of Lift for easy splicing -}

deriving instance TH.Lift Part

instance TH.Lift Day where
  lift (dayInt -> i) = [|mkDay_ i|]
  liftTyped (dayInt -> i) = [||mkDay_ i||]

--------------------------------------------------------------------------------

{-
Usage:

import AOC2015.Day01 (day01a, day01b)
import AOC2015.Day02 (day02a, day02b)
etc...

challenges :: ChallengeMap
challenges = mkChallengeMap $solutionList
-}

mkChallengeMap :: [(Day, (Part, SomeSolution))] -> ChallengeMap
mkChallengeMap = M.unionsWith M.union . map (uncurry M.singleton . second (uncurry M.singleton))

solutionList :: TH.ExpQ
solutionList = (TH.listE . catMaybes) =<< traverse specExp challengeSpecUniverse

--------------------------------------------------------------------------------

challengeSpecUniverse :: [ChallengeSpec]
challengeSpecUniverse = CS <$> [minBound .. maxBound] <*> [minBound .. maxBound]

specName :: ChallengeSpec -> String
specName CS {..} = printf "day%02d%c" (dayInt _csDay) (partChar _csPart)

--------------------------------------------------------------------------------

specExp :: ChallengeSpec -> TH.Q (Maybe TH.ExpQ)
specExp cs@CS {..} = do
  mn <- TH.lookupValueName $ specName cs
  for mn $ \n -> pure [|(_csDay, (_csPart, MkSomeSol $(TH.varE n)))|]
