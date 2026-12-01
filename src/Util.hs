module Util (readFileMaybe, stripNewline, maybeToEither, eitherIO) where

import Control.Applicative (Alternative (empty))
import Control.DeepSeq (force)
import Control.Exception (evaluate, tryJust)
import Control.Monad (guard, (<=<))
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import System.IO.Error (isDoesNotExistError)

stripNewline :: String -> String
stripNewline = reverse . dropWhile (== '\n') . reverse

eitherToMaybe :: (Alternative m) => Either e a -> m a
eitherToMaybe = either (const empty) pure

maybeToEither :: e -> Maybe a -> Either e a
maybeToEither e = maybe (Left e) Right

readFileMaybe :: FilePath -> IO (Maybe String)
readFileMaybe = (traverse (evaluate . force) . eitherToMaybe) <=< tryJust (guard . isDoesNotExistError) . readFile

eitherIO :: ExceptT [String] IO a -> IO a
eitherIO e =
  runExceptT e >>= \case
    Left errs -> fail $ unlines errs
    Right a -> return a
