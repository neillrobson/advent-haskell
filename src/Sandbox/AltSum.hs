module Sandbox.AltSum (allGood, allBad, firstBad, secondBad) where

import Control.Applicative (asum)
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Data.Functor.Identity (Identity (Identity))

type TransError = ExceptT [String] Identity String

goodOne :: TransError
goodOne = ExceptT $ Identity $ Right "hello"

goodTwo :: TransError
goodTwo = ExceptT $ Identity $ Right "beautiful"

goodThree :: TransError
goodThree = ExceptT $ Identity $ Right "world"

badOne :: TransError
badOne = ExceptT $ Identity $ Left ["first error"]

badTwo :: TransError
badTwo = ExceptT $ Identity $ Left ["second error"]

badThree :: TransError
badThree = ExceptT $ Identity $ Left ["third error"]

allGood :: TransError
allGood = asum [goodOne, goodTwo, goodThree]

firstBad :: TransError
firstBad = asum [badOne, goodTwo, goodThree]

secondBad :: TransError
secondBad = asum [goodOne, badTwo, goodThree]

allBad :: TransError
allBad = asum [badOne, badTwo, badThree]

-- ghci> allGood
-- ExceptT (Identity (Right "hello"))
-- ghci> firstBad
-- ExceptT (Identity (Right "beautiful"))
-- ghci> secondBad
-- ExceptT (Identity (Right "hello"))
-- ghci> allBad
-- ExceptT (Identity (Left ["first error","second error","third error"]))
-- ghci>
