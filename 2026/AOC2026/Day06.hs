module AOC2026.Day06 () where

import Control.Monad (guard)
import Data.IntMap (IntMap)
import qualified Data.IntMap as M
import Data.List (find, foldl1', intersect, (\\))
import qualified Data.Sequence as Seq

{-
Start at any corner.
Invariant: you only have two adjacent vertices up for consideration.
From those two vertices' adjacency lists, find the untouched shared vertex.
Add that vertex to some list to find the midpoint of.
Repeat until you hit the opposite corner.
-}

type Graph = IntMap [Int]

solveA :: Graph -> Maybe Int
solveA g = do
  c <- findCorner g
  return $ middle $ getDiagonal g c

findCorner :: Graph -> Maybe Int
findCorner = M.foldrWithKey go Nothing
  where
    go i vs acc = if length vs == 2 then Just i else acc

middle :: [a] -> a
middle xs =
  let xSeq = Seq.fromList xs
   in Seq.index xSeq $ Seq.length xSeq `div` 2

getDiagonal :: Graph -> Int -> [Int]
getDiagonal graph start = go $ Just (start, [])
  where
    go Nothing = []
    go (Just (next, omit)) = next : go (findDiag graph omit next)

-- | Graph, previous square vertices to omit, current vertex.
-- Returns the found vertex and traversed square vertices
findDiag :: Graph -> [Int] -> Int -> Maybe (Int, [Int])
findDiag g omit v = do
  adj <- M.lookup v g
  let next = adj \\ omit
  nextAdj <- traverse (`M.lookup` g) next
  guard $ not (null nextAdj)
  found <- find (/= v) (foldl1' intersect nextAdj)
  return (found, next)

testGraph :: Graph
testGraph = M.fromList [(1, [2, 4]), (2, [1, 5, 3]), (3, [2, 6]), (4, [1, 5, 7]), (5, [2, 4, 6, 8]), (6, [3, 5, 9]), (7, [4, 8]), (8, [5, 7, 9]), (9, [6, 8])]
