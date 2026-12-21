module AOC2026.Day07 () where

import Control.Applicative ((<|>))
import Data.Map (Map)
import qualified Data.Map as M

newtype Thunk = MkT (Map String Thunk -> Maybe (Int, Int))

getPosition :: String -> Map String Thunk -> Maybe (Int, Int)
getPosition s m = do
  (MkT f) <- M.lookup s m
  f m

atThunk :: (Int, Int) -> Thunk
atThunk = MkT . const . Just

fromThunk :: (Int, Int) -> String -> Thunk
fromThunk (dx, dy) key = MkT $ \m -> do
  (MkT f) <- M.lookup key m
  (x, y) <- f m
  return (x + dx, y + dy)

betweenThunk :: String -> String -> Thunk
betweenThunk a b = MkT $ \m -> do
  (MkT fa) <- M.lookup a m
  (MkT fb) <- M.lookup b m
  (xa, ya) <- fa m
  (xb, yb) <- fb m
  return (div (xa + xb) 2, div (ya + yb) 2)

orElse :: Thunk -> Thunk -> Thunk
orElse (MkT f) (MkT g) = MkT $ \m -> f m <|> g m
