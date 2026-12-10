module Run (ChallengeBundle (CB), mainFor) where

import Advent (Day, Part (..), mkDay)
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Core (run)
import qualified Data.Map as M
import Discover (ChallengeMap)
import Load (challengeData)
import System.Environment (getArgs)
import Text.Read (readMaybe)
import Util (eitherIO)

data ChallengeBundle = CB
  { _cbYear :: Integer,
    _cbMap :: ChallengeMap
  }

--------------------------------------------------------------------------------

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
loadInput yr day = eitherIO $ ExceptT $ challengeData yr day

runChallenge :: Integer -> ChallengeMap -> Day -> Part -> IO ()
runChallenge yr cm day part = do
  someSol <- case M.lookup day cm >>= M.lookup part of
    Just ss -> pure ss
    Nothing -> fail "not yet implemented"
  inp <- loadInput yr day
  run inp someSol
