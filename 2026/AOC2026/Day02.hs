module AOC2026.Day02 (day02a) where

import Core ((:~>) (MkSol))
import Data.Foldable (Foldable (foldl'))
import Util (stripNewline)

day02a :: [Waypoint] :~> Integer
day02a = MkSol (parse . stripNewline) (Just . solveA) show

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq, Show)

charToWaypoint :: Char -> Maybe Waypoint
charToWaypoint = \case
  'r' -> Just Red
  'o' -> Just Orange
  'y' -> Just Yellow
  'g' -> Just Green
  'b' -> Just Blue
  'v' -> Just Violet
  _ -> Nothing

parse :: String -> Maybe [Waypoint]
parse = traverse charToWaypoint

waypoints :: [Waypoint]
waypoints = cycle [Red, Orange, Yellow, Green, Blue, Violet]

nextDist :: Waypoint -> Waypoint -> Int
nextDist a b = (+ 1) $ length $ takeWhile (/= b) $ tail $ dropWhile (/= a) waypoints

solveA :: [Waypoint] -> Integer
solveA = toInteger . snd . foldl' (\(a, i) b -> (b, i + nextDist a b)) (Red, 0)

--------------------------------------------------------------------------------

-- data CharCounts = CC
--   { _r :: Integer,
--     _o :: Integer,
--     _y :: Integer,
--     _g :: Integer,
--     _b :: Integer,
--     _v :: Integer
--   }

-- noChars :: CharCounts
-- noChars = CC 0 0 0 0 0 0

-- countInstructions :: String -> CharCounts
-- countInstructions = foldl' countInstr noChars

-- countInstr :: CharCounts -> Char -> CharCounts
-- countInstr cc@(CC r o y g b v) = \case
--   'r' -> cc {_r = r + 1}
--   'o' -> cc {_o = o + 1}
--   'y' -> cc {_y = y + 1}
--   'g' -> cc {_g = g + 1}
--   'b' -> cc {_b = b + 1}
--   'v' -> cc {_v = v + 1}
--   _ -> cc
