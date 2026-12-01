module Load (challengeData) where

import Advent (AoC (AoCInput), AoCError (..), AoCOpts, AoCUserAgent (AoCUserAgent), Day, dayInt, defaultAoCOpts, runAoC)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Control.Applicative (asum)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import Data.Bifunctor (Bifunctor (bimap))
import Data.Text (pack, unpack)
import System.FilePath ((<.>))
import Text.Printf (printf)
import Util (maybeToEither, readFileMaybe)

type Input = Either [String] String

inputPath :: Integer -> Day -> FilePath
inputPath year (dayInt -> d) = printf "data/%04d/%02d" year d <.> ".txt"

getOpts :: ExceptT [String] IO AoCOpts
getOpts = do
  Cfg {..} <- liftIO $ configFile defConfPath
  email <- ExceptT $ pure $ maybeToEither ["email required"] _cfgEmail
  repo <- ExceptT $ pure $ maybeToEither ["repo required"] _cfgRepo
  key <- ExceptT $ pure $ maybeToEither ["session key required"] _cfgSession
  let agent = AoCUserAgent (pack repo) (pack email)
  return $ defaultAoCOpts agent 2015 key

challengeData :: Integer -> Day -> IO Input
challengeData yr day = do
  runExceptT $ asum [ExceptT $ maybeToEither [printf "file not found at %s" path] <$> readFileMaybe path, fetchInput]
  where
    path = inputPath yr day
    fetchInput :: ExceptT [String] IO String
    fetchInput = do
      opts <- getOpts
      inp <- ExceptT $ bimap showAoCError unpack <$> runAoC opts (AoCInput day)
      liftIO $ writeFile path inp
      return inp

showAoCError :: AoCError -> [String]
showAoCError = \case
  AoCClientError e -> ["error contacting server.", printf "server response: %s" (show e)]
  AoCReleaseError _ -> ["challenge not yet released."]
  AoCThrottleError -> ["too many requests; slow down!"]
