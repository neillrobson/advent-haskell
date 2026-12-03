module AOC2026 (main) where

import qualified Data.Map as M
import Run (ChallengeBundle (CB), ChallengeMap, mainFor)

challenges :: ChallengeMap
challenges = M.empty

main :: IO ()
main = mainFor $ CB 2026 challenges
