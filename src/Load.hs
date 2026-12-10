module Load (challengeData) where

import Advent (AoC (AoCInput), AoCError (..), AoCOpts, AoCUserAgent (AoCUserAgent), Day, dayInt, defaultAoCOpts, runAoC)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Control.Applicative (asum)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import Data.Bifunctor (Bifunctor (bimap))
import Data.Text (pack, unpack)
import Discover (ChallengeSpec)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (<.>))
import Text.Printf (printf)
import Util (maybeToError, readFileMaybe)

type Input = Either [String] String

data ChallengePaths = CP
  { _cpInput :: FilePath,
    _cpTests :: FilePath
  }

challengePaths :: Integer -> ChallengeSpec -> ChallengePaths
challengePaths = undefined

inputPath :: Integer -> Day -> FilePath
inputPath year (dayInt -> d) = printf "data/%04d/%02d" year d <.> ".txt"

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

challengeData :: Integer -> Day -> IO Input
challengeData yr day = do
  ensureDirectories path
  runExceptT $ asum [maybeToError [printf "file not found at %s" path] =<< liftIO (readFileMaybe path), fetchInput]
  where
    path = inputPath yr day
    fetchInput :: ExceptT [String] IO String
    fetchInput = do
      opts <- getOpts yr
      inp <- ExceptT $ bimap showAoCError unpack <$> runAoC opts (AoCInput day)
      liftIO $ writeFile path inp
      return inp

showAoCError :: AoCError -> [String]
showAoCError = \case
  AoCClientError e -> ["error contacting server.", printf "server response: %s" (show e)]
  AoCReleaseError _ -> ["challenge not yet released."]
  AoCThrottleError -> ["too many requests; slow down!"]
