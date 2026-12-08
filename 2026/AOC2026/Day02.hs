module AOC2026.Day02 (day02a, day02b) where

import Control.Monad (unless)
import Control.Monad.State (MonadState (get, put), State, evalState, gets)
import Core ((:~>) (MkSol))
import Data.Foldable (Foldable (foldl'))
import Data.Map (Map)
import qualified Data.Map as M
import Util (stripNewline)

day02a :: [Waypoint] :~> Integer
day02a = MkSol (parse . stripNewline) (Just . solveA) show

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq, Ord, Show)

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

wps :: [Waypoint]
wps = [Red, Orange, Yellow, Green, Blue, Violet]

waypoints :: [Waypoint]
waypoints = cycle wps

nextDist :: Waypoint -> Waypoint -> Int
nextDist a b = (+ 1) $ length $ takeWhile (/= b) $ tail $ dropWhile (/= a) waypoints

solveA :: [Waypoint] -> Integer
solveA = toInteger . snd . foldl' (\(a, i) b -> (b, i + nextDist a b)) (Red, 0)

--------------------------------------------------------------------------------

day02b :: [Waypoint] :~> Integer
day02b = MkSol (parse . stripNewline) (Just . solveB) show

countInstructions :: [Waypoint] -> Map Waypoint Integer
countInstructions = foldl' (flip $ M.alter (Just . maybe 1 (+ 1))) M.empty

data TravelState = TS
  { tsPos :: Waypoint,
    tsMap :: Map Waypoint Integer,
    tsDist :: Integer
  }
  deriving (Show)

wpsAfter :: Waypoint -> [Waypoint]
wpsAfter wp = take (length wps) $ tail $ dropWhile (/= wp) waypoints

takeStep :: State TravelState ()
takeStep = do
  TS {..} <- get
  let wpsRemaining = dropWhile ((== 0) . snd) $ map (\wp -> (wp, M.findWithDefault 0 wp tsMap)) $ reverse $ wpsAfter tsPos
  case wpsRemaining of
    [] -> return ()
    ((newPos, count) : _) -> do
      let stepDist = 6 * (count - 1) + toInteger (length wpsRemaining)
          newDist = stepDist + tsDist
          newMap = M.delete newPos tsMap
      put $ TS newPos newMap newDist

takeSteps :: State TravelState ()
takeSteps = do
  old <- gets tsDist
  takeStep
  new <- gets tsDist
  unless (old == new) takeSteps

solveB :: [Waypoint] -> Integer
solveB inp = evalState (takeSteps >> gets tsDist) $ TS Red instrs 0
  where
    instrs = countInstructions inp
