module Util (readFileMaybe, stripNewline, maybeToError, eitherIO, eitherToAlternative) where

import Control.Applicative (Alternative (empty))
import Control.DeepSeq (force)
import Control.Exception (evaluate, tryJust)
import Control.Monad (guard, (<=<))
import Control.Monad.Error.Class (MonadError (throwError))
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import System.IO.Error (isDoesNotExistError)

stripNewline :: String -> String
stripNewline = reverse . dropWhile (== '\n') . reverse

eitherToAlternative :: (Alternative m) => Either e a -> m a
eitherToAlternative = either (const empty) pure

maybeToError :: (MonadError e m) => e -> Maybe a -> m a
maybeToError e = maybe (throwError e) pure

readFileMaybe :: FilePath -> IO (Maybe String)
readFileMaybe = (traverse (evaluate . force) . eitherToAlternative) <=< tryJust (guard . isDoesNotExistError) . readFile

eitherIO :: ExceptT [String] IO a -> IO a
eitherIO e =
  runExceptT e >>= \case
    Left errs -> fail $ unlines errs
    Right a -> return a
