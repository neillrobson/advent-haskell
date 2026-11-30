module Util (readFileMaybe, stripNewline, maybeToEither) where

import Control.Applicative (Alternative (empty))
import Control.DeepSeq (force)
import Control.Exception (evaluate, tryJust)
import Control.Monad (guard, (<=<))
import System.IO.Error (isDoesNotExistError)

stripNewline :: String -> String
stripNewline = reverse . dropWhile (== '\n') . reverse

eitherToMaybe :: (Alternative m) => Either e a -> m a
eitherToMaybe = either (const empty) pure

maybeToEither :: e -> Maybe a -> Either e a
maybeToEither e = maybe (Left e) Right

readFileMaybe :: FilePath -> IO (Maybe String)
readFileMaybe = (traverse (evaluate . force) . eitherToMaybe) <=< tryJust (guard . isDoesNotExistError) . readFile
