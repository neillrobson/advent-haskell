module AOC2026.Day03 () where

import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Traversable (for)

data MapState = MS
  { _msBounds :: (Int, Int),
    _msGrid :: Set (Int, Int)
  }
  deriving (Show)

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

squareCount :: MapState -> (Int, Int) -> Int
squareCount (MS (w, h) grid) (xa, ya) = check (xa + 1) (ya + 1)
  where
    check xb yb
      | xb >= w || yb >= h = 0
      | otherwise = (if currentSquare then 1 else 0) + check (xb + 1) (yb + 1)
      where
        currentSquare = all (`S.member` grid) [(xa, yb), (xb, ya), (xb, yb)]
