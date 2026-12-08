module AOC2026 (main) where

import AOC2026.Day01 (day01a, day01b)
import Discover (mkChallengeMap, solutionList)
import Run (ChallengeBundle (CB), ChallengeMap, mainFor)

challenges :: ChallengeMap
challenges = mkChallengeMap $$solutionList

main :: IO ()
main = mainFor $ CB 2026 challenges
