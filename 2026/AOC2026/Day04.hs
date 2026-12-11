module AOC2026.Day04 (day04a) where

import Control.Applicative (asum)
import Control.Monad (when)
import Control.Monad.State (MonadState (get, put), StateT, execStateT)
import Core ((:~>) (MkSol))
import Data.List (inits)
import Data.Sequence (Seq (Empty, (:<|)), fromList, (|>))
import Text.Printf (printf)
import Util (stripNewline)

day04a :: [String] :~> Integer
day04a = MkSol (Just . lines . stripNewline) (Just . solveA) show

tryChar :: Char -> StateT (Seq Char) Maybe Char
tryChar c = do
  st <- get
  (a, rest) <- case st of
    Empty -> fail "no chars in sequence"
    a :<| rest -> pure (a, rest)
  let b = if a == '?' then c else a
  when (c /= '?' && b /= c) $ fail $ printf "cannot unify %c with desired %c" c b
  put $ rest |> b
  return c

tryStr :: String -> StateT (Seq Char) Maybe String
tryStr = traverse tryChar

{-
runStateT (tryStr "o??v???y") (fromList "ovyvo")
Just ("o??v???y",fromList "voovy")

runStateT (tryStr "o??v???y") (fromList "o??v?")
Just ("o??v???y",fromList "v?o?y")
-}

shortestPrefix :: String -> Integer
shortestPrefix s =
  let prefixes = inits s
      shortest = asum $ map (execStateT (tryStr s) . fromList) prefixes
   in toInteger $ maybe (length s) length shortest

solveA :: [String] -> Integer
solveA = sum . map shortestPrefix
