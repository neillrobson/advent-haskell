module AOC2015 (main) where

import AOC2015.Day01
import AOC2015.Day02
import Discover (mkChallengeMap, solutionList)
import Run (ChallengeBundle (CB), ChallengeMap, mainFor)

challenges :: ChallengeMap
challenges = mkChallengeMap $$solutionList

cb2015 :: ChallengeBundle
cb2015 = CB 2015 challenges

main :: IO ()
main = mainFor cb2015
