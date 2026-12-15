module AOC2026.Day05 (day05a, day05b) where

import Control.Monad (unless)
import Control.Monad.State (MonadState (get, put), State, execState)
import Core ((:~>) (MkSol))
import Data.List (nub, sort)
import Data.Text (pack, replace, unpack)
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L

day05a :: [Button] :~> Integer
day05a = MkSol mainParse (Just . solveA) show

day05b :: [Button] :~> Integer
day05b = MkSol mainParse (Just . solveB) show

--------------------------------------------------------------------------------

solveA :: [Button] -> Integer
solveA = sum . nub . map applyButtons . combosUpTo 3

combosUpTo :: Int -> [a] -> [[a]]
combosUpTo 0 _ = [[]]
combosUpTo n xs = ((:) <$> xs <*> takeWhile ((== n') . length) prev) ++ prev
  where
    n' = n - 1
    prev = combosUpTo (n - 1) xs

applyButtons :: [Button] -> Integer
applyButtons = (`execState` 0) . sequence_

--------------------------------------------------------------------------------

-- Future optimization, we can definitely change the list to a Set, and avoid
-- both the sort and nub operations.

expandWorld :: [Button] -> [Integer] -> [Integer]
expandWorld bs is = sort $ nub $ execState <$> (pure () : bs) <*> is

converge :: (Eq a) => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

solveB :: [Button] -> Integer
solveB inp = sum $ converge (expandWorld inp) [0]

--------------------------------------------------------------------------------

data ButtonSpec = Append Integer | Mult Integer | Div Integer | Replace Integer Integer | Octal | Bksp
  deriving (Show, Eq)

type Button = State Integer ()

toButton :: ButtonSpec -> Button
toButton = \case
  Append i -> bAppend i
  Mult i -> bMult i
  Div i -> bDiv i
  Replace a b -> bReplace a b
  Octal -> bOctal
  Bksp -> bBksp

bAppend :: Integer -> Button
bAppend a = do
  s <- get
  unless (s > 999) $ put $ if s == 0 then a else read (show s ++ show a)

bMult :: Integer -> Button
bMult a = do
  s <- get
  let s' = s * a
  unless (s' > 9999) $ put s'

bDiv :: Integer -> Button
bDiv a = get >>= put . (`div` a)

bReplace :: Integer -> Integer -> Button
bReplace (show -> a) (show -> b) = do
  (show -> s) <- get
  put $ read $ repl a b s
  where
    repl (pack -> ta) (pack -> tb) (pack -> s) = unpack $ replace ta tb s

bOctal :: Button
bOctal = do
  s <- get
  let s' = octalRep s
  unless (s' > 9999) $ put s'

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
mainParse = MP.parseMaybe (map toButton <$> parseButtons)

parseButtons :: Parser [ButtonSpec]
parseButtons = MP.many parseButton <* MP.eof

parseBBody :: Parser ButtonSpec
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

parseButton :: Parser ButtonSpec
parseButton = withBrackets parseBBody

withBrackets :: Parser ButtonSpec -> Parser ButtonSpec
withBrackets = L.lexeme MP.space . MP.between (MP.char '[') (MP.char ']')

parseBAppend :: Parser ButtonSpec
parseBAppend = do
  i <- MP.digitChar
  return $ Append $ read [i]

parseBMult :: Parser ButtonSpec
parseBMult = do
  _ <- MP.char '*'
  i <- MP.digitChar
  return $ Mult $ read [i]

parseBDiv :: Parser ButtonSpec
parseBDiv = do
  _ <- MP.char '/'
  i <- MP.digitChar
  return $ Div $ read [i]

parseBReplace :: Parser ButtonSpec
parseBReplace = do
  a <- MP.digitChar
  _ <- MP.string "->"
  b <- MP.digitChar
  return $ Replace (read [a]) (read [b])

parseBOctal :: Parser ButtonSpec
parseBOctal = MP.string "oct" >> pure Octal

parseBBksp :: Parser ButtonSpec
parseBBksp = MP.string "bksp" >> pure Bksp
