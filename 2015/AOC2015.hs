module AOC2015 (main) where

import AOC2015.Day01
import AOC2015.Day02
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
      ),
      ( mkDay_ 2,
        M.fromList
          [ (Part1, MkSomeSol day02a),
            (Part2, MkSomeSol day02b)
          ]
      )
    ]

cb2015 :: ChallengeBundle
cb2015 = CB 2015 challenges

main :: IO ()
main = mainFor cb2015
