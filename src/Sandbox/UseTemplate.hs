{-# OPTIONS_GHC -ddump-splices #-}
{-# OPTIONS_GHC -ddump-to-file #-}

module Sandbox.UseTemplate (lookupTable) where

import Sandbox.Template (bigBadMathProblem, precompute)

$(precompute [1 .. 10])
