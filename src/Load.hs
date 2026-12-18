module Load (ChallengeSpec (..), TestData (..), ChallengeData (..), challengeData, challengeData_) where

import Advent (AoC (AoCInput), AoCError (..), AoCOpts, AoCUserAgent (AoCUserAgent), Day, Part (..), dayInt, defaultAoCOpts, mkDay_, partChar, runAoC)
import Config (Config (Cfg, _cfgEmail, _cfgRepo, _cfgSession), configFile, defConfPath)
import Control.Applicative (asum)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import Data.Bifunctor (Bifunctor (bimap))
import qualified Data.Map as M
import Data.Text (pack, unpack)
import Data.Void (Void)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (<.>))
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import Text.Printf (printf)
import Util (maybeToError, readFileMaybe)
import Util.DynoMap (DynoMap)

data ChallengeSpec = CS
  { _csDay :: Day,
    _csPart :: Part
  }

data TestData = TD
  { _tdInput :: String,
    _tdAnswer :: String,
    _tdDyno :: DynoMap
  }
  deriving (Show)

data ChallengeData = CD
  { _cdInput :: Either [String] String,
    _cdTests :: [TestData]
  }
  deriving (Show)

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
  tests <-
    readFileMaybe _cpTests >>= \case
      Nothing -> pure []
      Just s -> case MP.parse parseTests _cpTests s of
        Left e -> [] <$ putStrLn (MP.errorBundlePretty e)
        Right t -> pure t
  return $ CD inp tests
  where
    CP {..} = challengePaths yr cs
    fetchInput :: ExceptT [String] IO String
    fetchInput = do
      opts <- getOpts yr
      inp <- ExceptT $ bimap showAoCError unpack <$> runAoC opts (AoCInput _csDay)
      liftIO $ writeFile _cpInput inp
      return inp

challengeData_ :: Integer -> Integer -> Integer -> IO ChallengeData
challengeData_ yr dInt pInt = challengeData yr cs
  where
    day = mkDay_ dInt
    part = if pInt == 1 then Part1 else Part2
    cs = CS day part

--------------------------------------------------------------------------------

type Parser = MP.Parsec Void String

parseTests :: Parser [TestData]
parseTests = MP.many parseOne <* MP.eof
  where
    parseOne = do
      inp <- MP.manyTill MP.anySingle (MP.lookAhead "\n>>>") <* MP.eol
      dyno <- parseDyno
      ans <- ">>>" *> MP.space1 *> MP.many (MP.noneOf ['\n']) <* "\n"
      return $ TD inp ans dyno

parseDyno :: Parser DynoMap
parseDyno = do
  pairs <- MP.manyTill parsePair $ MP.lookAhead ">>> "
  return $ M.fromList pairs

parsePair :: Parser (String, Int)
parsePair = do
  _ <- ">>>"
  key <- MP.many (MP.anySingleBut ':') <* ":"
  val <- MP.many MP.digitChar <* MP.eol
  return (key, read val)

--------------------------------------------------------------------------------

showAoCError :: AoCError -> [String]
showAoCError = \case
  AoCClientError e -> ["error contacting server.", printf "server response: %s" (show e)]
  AoCReleaseError _ -> ["challenge not yet released."]
  AoCThrottleError -> ["too many requests; slow down!"]
