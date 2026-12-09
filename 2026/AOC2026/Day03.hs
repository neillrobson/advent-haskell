module AOC2026.Day03 () where

import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Traversable (for)

parse :: String -> Maybe (Set (Int, Int))
parse s = do
  sets <- for (zip [0 ..] $ lines s) $ uncurry parseLine
  return $ S.unions sets

parseLine :: Int -> String -> Maybe (Set (Int, Int))
parseLine y s = do
  coords <- for (zip [0 ..] s) $ \(x, c) -> case c of
    '#' -> Just $ Just (x, y)
    '.' -> Just Nothing
    _ -> Nothing
  return $ S.fromList $ catMaybes coords
