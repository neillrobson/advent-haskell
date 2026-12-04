module Sandbox.Template (bigBadMathProblem, precompute) where

import Debug.Trace (trace)
import Language.Haskell.TH (Body (NormalB), Clause (Clause), Dec (FunD, SigD), DecsQ, Exp (AppE, LitE, VarE), Lit (IntegerL, RationalL), Pat (LitP, VarP), Type (AppT, ArrowT, ConT), mkName)

-- Tutorial source: https://www.parsonsmatt.org/2015/11/15/template_haskell.html

-- | The "expensive function" we wish to precompute.
bigBadMathProblem :: Int -> Double
bigBadMathProblem i = (trace $ "calling bbmp with i = " ++ show i) (fromIntegral i / 2)

-- Goal: auto-generate a function like the following...

{-
lookupTable :: Int -> Double
lookupTable 0 = 0.0
lookupTable 1 = 0.5
lookupTable 2 = 1.0
...
lookupTable x = bigBadMathProblem x
-}

precompute :: [Int] -> DecsQ
precompute xs = do
  let name = mkName "lookupTable"
      patterns = map intToPat xs
      bodies = map precomputeInteger xs
      precomputedClauses = zipWith (\p b -> Clause [p] (NormalB b) []) patterns bodies
      xName = mkName "x"
      xBody = VarE (mkName "bigBadMathProblem") `AppE` VarE xName
      lastClause = Clause [VarP xName] (NormalB xBody) []
      clauses = precomputedClauses ++ [lastClause]
      func = FunD name clauses
      sig = SigD name (AppT (AppT ArrowT (ConT ''Int)) (ConT ''Double))
  return [sig, func]

intToPat :: Int -> Pat
intToPat = LitP . IntegerL . toInteger

precomputeInteger :: Int -> Exp
precomputeInteger = LitE . RationalL . toRational . bigBadMathProblem
