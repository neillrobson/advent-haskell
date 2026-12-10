module Run (ChallengeBundle (CB), mainFor) where

import Advent (Part (..), mkDay)
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Core (run)
import Discover (ChallengeMap, ChallengeSpec (..), lookupSolution)
import Load (ChallengeData (_cdInput), challengeData)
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
  cs <- case parse args of
    Left err -> fail err
    Right spec -> return spec
  runChallenge _cbYear _cbMap cs

parse :: [String] -> Either String ChallengeSpec
parse [] = Left "no arguments given"
parse [_] = Left "not enough arguments given"
parse (d : p : _) = do
  di <- maybe (Left $ "cannot parse day: " ++ d) Right $ readMaybe d
  day <- maybe (Left $ "day out of bounds: " ++ d) Right $ mkDay di
  part <- case p of
    "a" -> Right Part1
    "b" -> Right Part2
    _ -> Left $ "invalid part: " ++ p
  return $ CS day part

loadInput :: Integer -> ChallengeSpec -> IO String
loadInput yr cs = eitherIO $ ExceptT $ _cdInput <$> challengeData yr cs

runChallenge :: Integer -> ChallengeMap -> ChallengeSpec -> IO ()
runChallenge yr cm cs = do
  someSol <- case lookupSolution cs cm of
    Just ss -> pure ss
    Nothing -> fail "not yet implemented"
  inp <- loadInput yr cs
  run inp someSol
