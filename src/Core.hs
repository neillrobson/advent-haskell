module Core ((:~>) (..), run, runSol, test, testSol, SomeSolution (..)) where

import Control.Monad (forM_, (<=<))
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Text.Printf (printf)
import Util.DynoMap (DynoMap)

data a :~> b = MkSol
  { sParse :: String -> Maybe a,
    sSolve :: (?dyno :: DynoMap) => a -> Maybe b,
    sShow :: b -> String
  }

data SomeSolution = forall a b. MkSomeSol (a :~> b)

execSol :: a :~> b -> String -> Maybe String
execSol MkSol {..} = fmap sShow . (sSolve <=< sParse)
  where
    ?dyno = M.empty

runSol :: String -> a :~> b -> IO ()
runSol inp sol = case execSol sol inp of
  Nothing -> fail "no solution found"
  Just out -> putStrLn out

run :: String -> SomeSolution -> IO ()
run inp (MkSomeSol sol) = runSol inp sol

--------------------------------------------------------------------------------

runOneTest :: (String, String) -> a :~> b -> IO (Maybe String)
runOneTest (inp, out) sol = do
  let act = execSol sol inp
  case act of
    Nothing -> putStr "X"
    Just val -> putStr $ if val == out then "." else "X"
  return act

testSol :: [(String, String)] -> a :~> b -> IO ()
testSol ts sol = do
  results <- traverse (`runOneTest` sol) ts
  putStrLn ""
  let fails = filter (\(_, e, a) -> Just e /= a) $ zipWith (uncurry (,,)) ts results
  forM_ fails $ \(inp, e, a) -> do
    putStrLn "==========="
    putStrLn "with input:"
    putStrLn inp
    putStrLn $ printf "got: %s; expected %s" (fromMaybe "Nothing" a) e

test :: [(String, String)] -> SomeSolution -> IO ()
test ts (MkSomeSol sol) = testSol ts sol
