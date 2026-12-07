module Discover (mkChallengeMap, solutionList) where

import Advent (Day, Part (..), dayInt, mkDay_, partChar)
import Core (SomeSolution (MkSomeSol))
import Data.Bifunctor (Bifunctor (second))
import qualified Data.Map as M
import Data.Traversable (for)
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Syntax as TH
import Run (ChallengeMap)
import Text.Printf (printf)

data ChallengeSpec = CS
  { _csDay :: Day,
    _csPart :: Part
  }

--------------------------------------------------------------------------------

mkChallengeMap :: [(Day, (Part, SomeSolution))] -> ChallengeMap
mkChallengeMap = M.unionsWith M.union . map (uncurry M.singleton . second (uncurry M.singleton))

solutionList :: TH.CodeQ [(Day, (Part, SomeSolution))]
solutionList = [||[(mkDay_ 1, (Part1, undefined))]||]

--------------------------------------------------------------------------------

liftDay :: Day -> TH.CodeQ Day
liftDay (dayInt -> i) = [||mkDay_ i||]

liftPart :: Part -> TH.CodeQ Part
liftPart = \case
  Part1 -> [||Part1||]
  Part2 -> [||Part2||]

specName :: ChallengeSpec -> String
specName CS {..} = printf "day%02d%c" (dayInt _csDay) (partChar _csPart)

--------------------------------------------------------------------------------

specExp :: ChallengeSpec -> TH.Q (Maybe (TH.TExp SomeSolution))
specExp cs = do
  mn <- TH.lookupValueName $ specName cs
  for mn $ \n -> do
    return $ someSolExp n

someSolExp :: TH.Name -> TH.TExp SomeSolution
someSolExp = TH.TExp . TH.AppE (TH.ConE 'MkSomeSol) . TH.VarE
