module AOC2026.Day01 (day01a, day01b) where

import Core ((:~>) (MkSol))
import Data.List (foldl', nub, sortOn)
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)

day01a :: [Integer] :~> Integer
day01a = MkSol (Just . parse) solveA show

day01b :: [Integer] :~> Integer
day01b = MkSol (Just . parse) solveB show

parse :: String -> [Integer]
parse = mapMaybe readMaybe . lines

count :: (Eq a) => a -> [a] -> Int
count a = foldl' (\i x -> if x == a then i + 1 else i) 0

uniqCount :: [Integer] -> [(Integer, Int)]
uniqCount xs = [(x, count x xs) | x <- nub xs]

topThreeProduct :: [(Integer, Int)] -> Maybe Integer
topThreeProduct ((a, _) : (b, _) : (c, _) : _) = Just $ a * b * c
topThreeProduct _ = Nothing

solveA :: [Integer] -> Maybe Integer
solveA = topThreeProduct . sortOn (negate . snd) . uniqCount

solveB :: [Integer] -> Maybe Integer
solveB = topThreeProduct . sortOn snd . uniqCount
