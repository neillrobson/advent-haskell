module Load (challengeData) where

import Advent (AoCOpts, AoCUserAgent (AoCUserAgent), Day, defaultAoCOpts)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Data.Text (pack)
import Main (inputPath)
import Text.Printf (printf)
import Util (maybeToEither, readFileMaybe)

type Input = Either [String] String

opts :: IO AoCOpts
opts = do
  Cfg {..} <- configFile defConfPath
  email <- maybe (fail "email required") pure _cfgEmail
  repo <- maybe (fail "repo required") pure _cfgRepo
  let agent = AoCUserAgent (pack repo) (pack email)
  key <- maybe (fail "session key required") pure _cfgSession
  return $ defaultAoCOpts agent 2015 key

challengeData :: Integer -> Day -> IO Input
challengeData yr day = do
  let path = inputPath yr day
  maybeToEither [printf "file not found at %s" path] <$> readFileMaybe path
