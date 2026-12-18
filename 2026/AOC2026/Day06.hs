module AOC2026.Day06 (day06a, day06b) where

import Control.Monad (guard)
import Core ((:~>) (MkSol))
import Data.IntMap (IntMap)
import qualified Data.IntMap as M
import Data.IntSet (IntSet)
import qualified Data.IntSet as S
import Data.List (find, foldl1', intersect, (\\))
import Data.Maybe (mapMaybe)
import Data.Sequence (Seq (Empty, (:<|)), (><))
import qualified Data.Sequence as Seq
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Printf (printf)
import Util (eitherToAlternative, maybeToError)
import Util.DynoMap (dyno_)

day06a :: Graph :~> Int
day06a = MkSol mainParse solveA show

day06b :: Graph :~> (Int, Int)
day06b =
  MkSol
    mainParse
    ( \g ->
        let x1 = fromIntegral $ dyno_ "x1" 47
            x2 = fromIntegral $ dyno_ "x2" 29
            x3 = fromIntegral $ dyno_ "x3" 56
            y1 = fromIntegral $ dyno_ "y1" 30
            y2 = fromIntegral $ dyno_ "y2" 59
            y3 = fromIntegral $ dyno_ "y3" 35
            node = dyno_ "node" 2026
         in solveB (x1, x2, x3) (y1, y2, y3) node g
    )
    show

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

type Coords = IntMap (Int, Int)

makeCoords :: Graph -> Either String Coords
makeCoords graph = do
  corner <- maybeToError "corner not found" $ findCorner graph
  nextNodes <- maybeToError (printf "adjacents for corner %d not found" corner) $ M.lookup corner graph
  let seedCoords = M.fromList $ case nextNodes of
        (a : b : _) -> [(corner, (0, 0)), (a, (1, 0)), (b, (0, 1))]
        (a : _) -> [(corner, (0, 0)), (a, (1, 0))]
        _ -> [(corner, (0, 0))]
  makeCoords' graph S.empty seedCoords $ Seq.fromList nextNodes

makeCoords' :: Graph -> IntSet -> Coords -> Seq Int -> Either String Coords
makeCoords' _ _ coords Empty = pure coords
makeCoords' graph queued coords (node :<| rest) = do
  adj <- maybeToError (printf "adjacents for node %d not found" node) $ M.lookup node graph
  let adjWithCoords = map ((,) =<< (`M.lookup` coords)) adj
      adjCoords = mapMaybe fst adjWithCoords
      toProcess = map snd $ filter ((== Nothing) . fst) adjWithCoords
      toQueue = filter (`S.notMember` queued) toProcess
      newQueue = rest >< Seq.fromList toQueue
      newQueued = foldr S.insert queued toQueue
  newCoords <-
    if M.member node coords
      then pure coords
      else do
        newCoord <- case adjCoords of
          ((a, b) : (c, d) : _) -> pure (max a c, max b d)
          ((a, b) : _) -> pure (a + signum a, b + signum b)
          _ -> Left $ printf "node %d has insufficient adjacent coords" node
        return $ M.insert node newCoord coords
  makeCoords' graph newQueued newCoords newQueue

-- testInp :: String
-- testInp = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"

-- testGraph :: Graph
-- testGraph = M.fromList [(1, [3, 6, 4]), (2, [9, 5]), (3, [8, 1]), (4, [9, 1]), (5, [2, 6, 7]), (6, [5, 1, 8, 9]), (7, [5, 8]), (8, [3, 6, 7]), (9, [4, 2, 6])]

{-
Transform:
old               new
[ x y 1 ]   [a d]   [x y]
[ x y 1 ] * [b e] = [x y]
[ x y 1 ]   [c f]   [x y]
-}

type R = Double

type Matrix = ((R, R, R), (R, R, R), (R, R, R))

adjDet :: Matrix -> (Matrix, R)
adjDet ((a, b, c), (d, e, f), (g, h, i)) =
  let a_ = e * i - f * h
      b_ = -(d * i - f * g)
      c_ = d * h - e * g
      d_ = -(b * i - c * h)
      e_ = a * i - c * g
      f_ = -(a * h - b * g)
      g_ = b * f - c * e
      h_ = -(a * f - c * d)
      i_ = a * e - b * d
      det = a * a_ + b * b_ + c * c_
   in (((a_, d_, g_), (b_, e_, h_), (c_, f_, i_)), det)

dot :: (Num a) => (a, a, a) -> (a, a, a) -> a
dot (a, b, c) (d, e, f) = a * d + b * e + c * f

coeffs :: ((R, R), (R, R), (R, R)) -> (R, R, R) -> (R, R, R)
coeffs ((x1, y1), (x2, y2), (x3, y3)) z =
  let m = ((x1, y1, 1.0), (x2, y2, 1.0), (x3, y3, 1.0))
      ((v1, v2, v3), det) = adjDet m
   in (dot v1 z / det, dot v2 z / det, dot v3 z / det)

{-
  4--9--2
  |  |  |
  1--6--5
  |  |  |
  3--8--7

  1: (0,1) (11,20)
  2: (2,0) (10,22)
  3: (0,2) (12,20)
-}

applyCoeffs :: (R, R, R) -> (R, R, R) -> (R, R) -> (R, R)
applyCoeffs (a, b, c) (d, e, f) (x, y) = (x', y')
  where
    x' = a * x + b * y + c
    y' = d * x + e * y + f

solveB :: (R, R, R) -> (R, R, R) -> Int -> Graph -> Maybe (Int, Int)
solveB xs ys node graph = do
  coords <- eitherToAlternative $ makeCoords graph
  (toR -> c1) <- M.lookup 1 coords
  (toR -> c2) <- M.lookup 2 coords
  (toR -> c3) <- M.lookup 3 coords
  let xCoeffs = coeffs (c1, c2, c3) xs
  let yCoeffs = coeffs (c1, c2, c3) ys
  (toR -> c2026) <- M.lookup node coords
  let (x, y) = applyCoeffs xCoeffs yCoeffs c2026
  return (floor x, floor y)
  where
    toR (a, b) = (fromIntegral a, fromIntegral b)
