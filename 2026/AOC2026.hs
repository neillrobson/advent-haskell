module AOC2026 (main) where

import AOC2026.Day01
import AOC2026.Day02
import AOC2026.Day03
import AOC2026.Day04
import AOC2026.Day05
import AOC2026.Day06
import AOC2026.Day07
import Discover (ChallengeMap, mkChallengeMap, solutionList)
import Run (ChallengeBundle (CB), mainFor)

challenges :: ChallengeMap
challenges = mkChallengeMap $solutionList

main :: IO ()
main = mainFor $ CB 2026 challenges
