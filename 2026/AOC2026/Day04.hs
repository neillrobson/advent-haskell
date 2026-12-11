module AOC2026.Day04 () where

import Control.Monad (when)
import Control.Monad.State (MonadState (get, put), StateT)
import Data.Sequence (Seq (Empty, (:<|)), (|>))
import Text.Printf (printf)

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
