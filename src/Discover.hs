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
challenges = mkChallengeMap $$solutionList
-}

mkChallengeMap :: [(Day, (Part, SomeSolution))] -> ChallengeMap
mkChallengeMap = M.unionsWith M.union . map (uncurry M.singleton . second (uncurry M.singleton))

solutionList :: TH.CodeQ [(Day, (Part, SomeSolution))]
solutionList = TH.unsafeCodeCoerce $ (TH.listE . map TH.unTypeCode . catMaybes) =<< traverse specExp challengeSpecUniverse

--------------------------------------------------------------------------------

challengeSpecUniverse :: [ChallengeSpec]
challengeSpecUniverse = CS <$> [minBound .. maxBound] <*> [minBound .. maxBound]

liftDay :: Day -> TH.CodeQ Day
liftDay (dayInt -> i) = [||mkDay_ i||]

liftPart :: Part -> TH.CodeQ Part
liftPart = \case
  Part1 -> [||Part1||]
  Part2 -> [||Part2||]

specName :: ChallengeSpec -> String
specName CS {..} = printf "day%02d%c" (dayInt _csDay) (partChar _csPart)

-- | Contains an unsafe coercion. Even with reification, there's no way to tell
-- CodeQ about any type information derived from the investigation.
someSolByName :: TH.Name -> TH.CodeQ SomeSolution
someSolByName n = TH.unsafeCodeCoerce [|MkSomeSol $(TH.varE n)|]

--------------------------------------------------------------------------------

specExp :: ChallengeSpec -> TH.Q (Maybe (TH.CodeQ (Day, (Part, SomeSolution))))
specExp cs@CS {..} = do
  mn <- TH.lookupValueName $ specName cs
  for mn $ \n -> pure [||($$(liftDay _csDay), ($$(liftPart _csPart), $$(someSolByName n)))||]
