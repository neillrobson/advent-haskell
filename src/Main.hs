module Main (main) where

import AOC2015.Day01 (day01a, day01b)
import AOC2015.Day02 (day02a, day02b)
import Advent (Day, Part (..), mkDay, mkDay_)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Core (SomeSolution (MkSomeSol), run)
import Data.Map (Map)
import qualified Data.Map as M
import Load (challengeData)
import System.Environment (getArgs)
import Text.Read (readMaybe)
import Util (eitherIO)

data ChallengeBundle = CB
  { _cbYear :: Integer,
    _cbMap :: ChallengeMap
  }

type ChallengeMap = Map Day (Map Part SomeSolution)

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

cb2015 :: ChallengeBundle
cb2015 = CB 2015 challenges

--------------------------------------------------------------------------------

main :: IO ()
main = mainFor cb2015

mainFor :: ChallengeBundle -> IO ()
mainFor CB {..} = do
  args <- getArgs
  (day, part) <- case parse args of
    Left err -> fail err
    Right dp -> return dp
  runChallenge _cbYear _cbMap day part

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

loadInput :: Integer -> Day -> IO String
loadInput yr day = eitherIO $ do
  cd <- liftIO $ challengeData yr day
  ExceptT $ pure cd

runChallenge :: Integer -> ChallengeMap -> Day -> Part -> IO ()
runChallenge yr cm day part = do
  someSol <- case M.lookup day cm >>= M.lookup part of
    Just ss -> pure ss
    Nothing -> fail "not yet implemented"
  inp <- loadInput yr day
  run inp someSol
