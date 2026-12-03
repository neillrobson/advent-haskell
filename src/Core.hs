module Core ((:~>) (..), run, runSol, SomeSolution (..)) where

import Control.Monad ((<=<))

data a :~> b = MkSol
  { sParse :: String -> Maybe a,
    sSolve :: a -> Maybe b,
    sShow :: b -> String
  }

data SomeSolution = forall a b. MkSomeSol (a :~> b)

execSol :: a :~> b -> String -> Maybe String
execSol MkSol {..} = fmap sShow . (sSolve <=< sParse)

runSol :: String -> a :~> b -> IO ()
runSol inp sol = case execSol sol inp of
  Nothing -> fail "no solution found"
  Just out -> putStrLn out

run :: String -> SomeSolution -> IO ()
run inp (MkSomeSol sol) = runSol inp sol
