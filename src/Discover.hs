module Discover (mkChallengeMap, solutionList) where

import Advent (Day, Part (..), dayInt, mkDay_, partChar)
import Core (SomeSolution (MkSomeSol))
import Data.Bifunctor (Bifunctor (second))
import qualified Data.Map as M
import Data.Maybe (catMaybes)
import Data.Traversable (for)
import qualified Language.Haskell.TH as TH
import Run (ChallengeMap)
import Text.Printf (printf)

data ChallengeSpec = CS
  { _csDay :: Day,
    _csPart :: Part
  }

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

liftDay :: Day -> TH.ExpQ
liftDay (dayInt -> i) = [|mkDay_ i|]

liftPart :: Part -> TH.ExpQ
liftPart = \case
  Part1 -> [|Part1|]
  Part2 -> [|Part2|]

specName :: ChallengeSpec -> String
specName CS {..} = printf "day%02d%c" (dayInt _csDay) (partChar _csPart)

someSolByName :: TH.Name -> TH.ExpQ
someSolByName n = [|MkSomeSol $(TH.varE n)|]

--------------------------------------------------------------------------------

specExp :: ChallengeSpec -> TH.Q (Maybe TH.ExpQ)
specExp cs@CS {..} = do
  mn <- TH.lookupValueName $ specName cs
  for mn $ \n -> pure [|($(liftDay _csDay), ($(liftPart _csPart), $(someSolByName n)))|]
