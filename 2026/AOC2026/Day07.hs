module AOC2026.Day07 () where

import Control.Applicative ((<|>))
import Control.Monad (join)
import Control.Monad.Reader (ReaderT (ReaderT, runReaderT))
import Data.Map (Map)
import qualified Data.Map as M

type Pos = (Int, Int)

type Env = Map String (Maybe Pos)

type Rule = ReaderT Env Maybe Pos

ruleFor :: String -> Rule
ruleFor k = ReaderT $ join . M.lookup k

atRule :: Pos -> Rule
atRule = pure

fromRule :: Pos -> String -> Rule
fromRule (dx, dy) key = do
  (x, y) <- ruleFor key
  return (x + dx, y + dy)

betweenRule :: String -> String -> Rule
betweenRule a b = do
  (ax, ay) <- ruleFor a
  (bx, by) <- ruleFor b
  return ((ax + bx) `div` 2, (ay + by) `div` 2)

orElseRule :: Rule -> Rule -> Rule
orElseRule = (<|>)

getPos :: String -> Map String Rule -> Maybe Pos
getPos s m = join $ M.lookup s env
  where
    env = fmap (`runReaderT` env) m
