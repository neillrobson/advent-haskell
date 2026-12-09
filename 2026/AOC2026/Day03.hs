module AOC2026.Day03 (day03a) where

import Core ((:~>) (MkSol))
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Traversable (for)

data MapState = MS
  { _msBounds :: (Int, Int),
    _msGrid :: Set (Int, Int)
  }
  deriving (Show)

day03a :: MapState :~> Int
day03a = MkSol parse (Just . solveA) show

--------------------------------------------------------------------------------

parse :: String -> Maybe MapState
parse s = do
  let lns = lines s
  let h = length lns
  w <- case lns of
    [] -> Nothing
    (l : _) -> Just $ length l
  sets <- for (zip [0 ..] lns) $ uncurry parseLine
  let grid = S.unions sets
  return $ MS (w, h) grid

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

solveA :: MapState -> Int
solveA ms@MS {..} = S.foldl' (\i coord -> i + squareCount ms coord) 0 _msGrid

--------------------------------------------------------------------------------

coordsForDiag :: (Int, Int) -> (Int, Int) -> Maybe [(Int, Int)]
coordsForDiag (xa, ya) (xb, yb) =
  let u = xb - xa
      v = yb - ya
      (dx, r) = (u + v) `divMod` 2
      dy = (v - u) `div` 2
   in if r == 0 then Just [(xa + dx, ya + dy), (xb, yb), (xa - dy, ya + dx)] else Nothing

diagsToCheck :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
diagsToCheck (x, y) (w, h) = (,) <$> [x .. w - 1] <*> [y + 1 .. h - 1]
