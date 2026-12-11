module AOC2026.Day05 () where

import Control.Monad.State (MonadState (get, put), State)
import Data.Text (pack, replace, unpack)

--------------------------------------------------------------------------------

type Button = State Integer ()

bAppend :: Integer -> Button
bAppend a = do
  s <- get
  put $ if s == 0 then a else read (show s ++ show a)

bMult :: Integer -> Button
bMult a = get >>= put . (* a)

bDiv :: Integer -> Button
bDiv a = get >>= put . (`div` a)

bReplace :: Integer -> Integer -> Button
bReplace (show -> a) (show -> b) = do
  (show -> s) <- get
  put $ read $ repl a b s
  where
    repl (pack -> ta) (pack -> tb) (pack -> s) = unpack $ replace ta tb s

bOctal :: Button
bOctal = get >>= put . octalRep

octalRep :: Integer -> Integer
octalRep 0 = 0
octalRep a = r + 10 * octalRep d
  where
    (d, r) = a `divMod` 8

bBksp :: Button
bBksp = get >>= put . (`div` 10)
