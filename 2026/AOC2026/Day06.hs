module AOC2026.Day06 (day06a) where

import Control.Monad (guard, unless)
import Control.Monad.ST (runST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT)
import Core ((:~>) (MkSol))
import Data.IntMap (IntMap)
import qualified Data.IntMap as M
import Data.List (find, foldl1', intersect, (\\))
import Data.Maybe (mapMaybe)
import Data.STRef (newSTRef, readSTRef)
import qualified Data.Sequence as Seq
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Printf (printf)
import Util (maybeToError)

day06a :: Graph :~> Int
day06a = MkSol mainParse solveA show

--------------------------------------------------------------------------------

type Parser = MP.Parsec Void String

mainParse :: String -> Maybe Graph
mainParse s = do
  edges <- MP.parseMaybe parseAll s
  return $ foldl' f M.empty edges
  where
    f g (k, v) = M.alter (Just . maybe [v] (v :)) k g

parseLine :: Parser [(Int, Int)]
parseLine = do
  i <- L.decimal <* MP.char '-'
  js <- MP.sepBy L.decimal (MP.char ',')
  return $ map (i,) js ++ map (,i) js

parseAll :: Parser [(Int, Int)]
parseAll = concat <$> (MP.many (L.lexeme MP.space parseLine) <* MP.eof)

--------------------------------------------------------------------------------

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

--------------------------------------------------------------------------------

coordGraph :: Graph -> Either String (IntMap (Int, Int))
coordGraph g = runST $ runExceptT $ do
  corner <- maybeToError "corner not found" $ findCorner g
  nextNodes <- maybeToError (printf "adjacents for corner %d not found" corner) $ M.lookup corner g
  let seedCoordList = case nextNodes of
        (a : b : _) -> [(corner, (0, 0)), (a, (1, 0)), (b, (0, 1))]
        (a : _) -> [(corner, (0, 0)), (a, (1, 0))]
        _ -> [(corner, (0, 0))]
  coordsRef <- lift $ newSTRef $ M.fromList seedCoordList
  let step Seq.Empty = pure ()
      step (node Seq.:<| rest) = do
        coords <- lift $ readSTRef coordsRef
        adj <- maybeToError (printf "adjacents for node %d not found" node) $ M.lookup node g
        let adjWithCoords = map ((,) =<< (`M.lookup` coords)) adj
            adjCoords = mapMaybe fst adjWithCoords
            toProcess = map snd $ filter ((== Nothing) . fst) adjWithCoords
        unless (M.member node coords) $ do
          return () -- [TODO]
        step $ rest Seq.>< Seq.fromList toProcess
  step $ Seq.fromList nextNodes
  lift $ readSTRef coordsRef
