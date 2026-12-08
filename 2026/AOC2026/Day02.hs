module AOC2026.Day02 (day02a) where

import Core ((:~>) (MkSol))
import Data.Foldable (Foldable (foldl'))
import Util (stripNewline)

day02a :: String :~> Integer
day02a = MkSol (Just . stripNewline) (Just . solveA) show

waypoints :: String
waypoints = cycle "roygbv"

nextDist :: Char -> Char -> Int
nextDist a b = (+ 1) $ length $ takeWhile (/= b) $ tail $ dropWhile (/= a) waypoints

solveA :: String -> Integer
solveA = toInteger . snd . foldl' (\(a, i) b -> (b, i + nextDist a b)) ('r', 0)
