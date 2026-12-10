module Load (ChallengeData (..), challengeData) where

import Advent (AoC (AoCInput), AoCError (..), AoCOpts, AoCUserAgent (AoCUserAgent), dayInt, defaultAoCOpts, partChar, runAoC)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Control.Applicative (asum)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import Data.Bifunctor (Bifunctor (bimap))
import Data.Text (pack, unpack)
import Discover (ChallengeSpec (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (<.>))
import Text.Printf (printf)
import Util (maybeToError, readFileMaybe)

data ChallengeData = CD
  { _cdInput :: Either [String] String,
    _cdTests :: [(String, String)]
  }

data ChallengePaths = CP
  { _cpInput :: FilePath,
    _cpTests :: FilePath
  }

challengePaths :: Integer -> ChallengeSpec -> ChallengePaths
challengePaths year CS {..} =
  CP
    { _cpInput = printf "data/%04d/%02d" year d <.> ".txt",
      _cpTests = printf "test-data/%04d/%02d%c" year d p <.> ".txt"
    }
  where
    d = dayInt _csDay
    p = partChar _csPart

getOpts :: Integer -> ExceptT [String] IO AoCOpts
getOpts yr = do
  Cfg {..} <- liftIO $ configFile defConfPath
  email <- maybeToError ["email required"] _cfgEmail
  repo <- maybeToError ["repo required"] _cfgRepo
  key <- maybeToError ["session key required"] _cfgSession
  let agent = AoCUserAgent (pack repo) (pack email)
  return $ defaultAoCOpts agent yr key

ensureDirectories :: FilePath -> IO ()
ensureDirectories = createDirectoryIfMissing True . takeDirectory

challengeData :: Integer -> ChallengeSpec -> IO ChallengeData
challengeData yr cs@CS {..} = do
  mapM_ ensureDirectories [_cpInput, _cpTests]
  inp <- runExceptT $ asum [maybeToError [printf "file not found at %s" _cpInput] =<< liftIO (readFileMaybe _cpInput), fetchInput]
  tests <- maybe [] parseTests <$> readFileMaybe _cpTests
  return $ CD inp tests
  where
    CP {..} = challengePaths yr cs
    fetchInput :: ExceptT [String] IO String
    fetchInput = do
      opts <- getOpts yr
      inp <- ExceptT $ bimap showAoCError unpack <$> runAoC opts (AoCInput _csDay)
      liftIO $ writeFile _cpInput inp
      return inp

parseTests :: String -> [(String, String)]
parseTests _ = []

showAoCError :: AoCError -> [String]
showAoCError = \case
  AoCClientError e -> ["error contacting server.", printf "server response: %s" (show e)]
  AoCReleaseError _ -> ["challenge not yet released."]
  AoCThrottleError -> ["too many requests; slow down!"]
