module AOC2026.Day05 () where

import Control.Monad.State (MonadState (get, put), State)
import Data.Text (pack, replace, unpack)
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP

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

--------------------------------------------------------------------------------

type Parser = MP.Parsec Void String

parseButtons :: Parser [Button]
parseButtons = MP.many parseButton <* MP.eof

parseButton :: Parser Button
parseButton = do
  undefined

withBrackets :: Parser Button -> Parser Button
withBrackets pb = MP.char '[' *> pb <* MP.char ']' <* MP.many MP.space
