module Main (inputPath, main) where

import AOC2015.Day01 (day01a, day01b)
import AOC2015.Day02 (day02a, day02b)
import Advent (Day, Part (..), dayInt, mkDay, mkDay_)
import Core (SomeSolution (MkSomeSol), runSome)
import Data.Map (Map)
import qualified Data.Map as M
import System.Environment (getArgs)
import System.FilePath ((<.>))
import Text.Printf (printf)
import Text.Read (readMaybe)

type ChallengeMap = Map Day (Map Part SomeSolution)

inputPath :: Integer -> Day -> FilePath
inputPath year (dayInt -> d) = printf "data/%04d/%02d" year d <.> ".txt"

challenges :: ChallengeMap
challenges =
  M.fromList
    [ ( mkDay_ 1,
        M.fromList
          [ (Part1, MkSomeSol day01a),
            (Part2, MkSomeSol day01b)
          ]
      ),
      ( mkDay_ 2,
        M.fromList
          [ (Part1, MkSomeSol day02a),
            (Part2, MkSomeSol day02b)
          ]
      )
    ]

--------------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  (day, part) <- case parse args of
    Left err -> fail err
    Right dp -> return dp
  runChallenge challenges day part

parse :: [String] -> Either String (Day, Part)
parse [] = Left "no arguments given"
parse [_] = Left "not enough arguments given"
parse (d : p : _) = do
  di <- maybe (Left $ "cannot parse day: " ++ d) Right $ readMaybe d
  day <- maybe (Left $ "day out of bounds: " ++ d) Right $ mkDay di
  part <- case p of
    "a" -> Right Part1
    "b" -> Right Part2
    _ -> Left $ "invalid part: " ++ p
  return (day, part)

runChallenge :: ChallengeMap -> Day -> Part -> IO ()
runChallenge cm day part = do
  someSol <- case M.lookup day cm >>= M.lookup part of
    Just ss -> pure ss
    Nothing -> fail "not yet implemented"
  runSome (inputPath 2015 day) someSol
