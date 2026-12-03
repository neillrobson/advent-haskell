module AOC2026 (main) where

import AOC2026.Day01 (day01a, day01b)
import Advent (Part (..), mkDay_)
import Core (SomeSolution (MkSomeSol))
import qualified Data.Map as M
import Run (ChallengeBundle (CB), ChallengeMap, mainFor)

challenges :: ChallengeMap
challenges =
  M.fromList
    [ ( mkDay_ 1,
        M.fromList
          [ (Part1, MkSomeSol day01a),
            (Part2, MkSomeSol day01b)
          ]
      )
    ]

main :: IO ()
main = mainFor $ CB 2026 challenges
