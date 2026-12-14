module AOC2026.Day05 (day05a) where

import Control.Monad.State (MonadState (get, put), State, execState)
import Core ((:~>) (MkSol))
import Data.List (nub, subsequences)
import Data.Text (pack, replace, unpack)
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L

day05a :: [Button] :~> Integer
day05a = MkSol mainParse (Just . solveA) show

--------------------------------------------------------------------------------

solveA :: [Button] -> Integer
solveA = sum . nub . map applyButtons . combosUpToThree

combosUpToThree :: [a] -> [[a]]
combosUpToThree = filter ((<= 3) . length) . subsequences

applyButtons :: [Button] -> Integer
applyButtons = (`execState` 0) . sequence_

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

mainParse :: String -> Maybe [Button]
mainParse = MP.parseMaybe parseButtons

parseButtons :: Parser [Button]
parseButtons = MP.many parseButton <* MP.eof

parseBBody :: Parser Button
parseBBody =
  MP.choice
    [ parseBMult,
      parseBDiv,
      -- replace and append share a common prefix
      MP.try parseBReplace,
      parseBAppend,
      parseBOctal,
      parseBBksp
    ]

parseButton :: Parser Button
parseButton = withBrackets parseBBody

withBrackets :: Parser Button -> Parser Button
withBrackets = L.lexeme MP.space . MP.between (MP.char '[') (MP.char ']')

parseBAppend :: Parser Button
parseBAppend = do
  i <- MP.digitChar
  return $ bAppend $ read [i]

parseBMult :: Parser Button
parseBMult = do
  _ <- MP.char '*'
  i <- MP.digitChar
  return $ bMult $ read [i]

parseBDiv :: Parser Button
parseBDiv = do
  _ <- MP.char '/'
  i <- MP.digitChar
  return $ bDiv $ read [i]

parseBReplace :: Parser Button
parseBReplace = do
  a <- MP.digitChar
  _ <- MP.string "->"
  b <- MP.digitChar
  return $ bReplace (read [a]) (read [b])

parseBOctal :: Parser Button
parseBOctal = MP.string "oct" >> pure bOctal

parseBBksp :: Parser Button
parseBBksp = MP.string "bksp" >> pure bBksp
