module Load (challengeData) where

import Advent (AoC (AoCInput), AoCError (..), AoCOpts, AoCUserAgent (AoCUserAgent), Day, defaultAoCOpts, runAoC)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Data.Bifunctor (Bifunctor (bimap))
import Data.Text (pack, unpack)
import Main (inputPath)
import Text.Printf (printf)
import Util (maybeToEither, readFileMaybe)

type Input = Either [String] String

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
  maybeToEither [printf "file not found at %s" path] <$> readFileMaybe path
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
