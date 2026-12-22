module AOC2026.Day07 (day07a, day07b) where

import Control.Applicative ((<|>))
import Control.Monad (guard, join, void)
import Control.Monad.RWS (MonadReader (ask), MonadState (get, put), RWS, evalRWS)
import Control.Monad.State (State, evalState)
import Control.Monad.Trans.Maybe (MaybeT (runMaybeT), hoistMaybe)
import Core ((:~>) (MkSol))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L

type Pos = (Int, Int)

type Env = Map String (Maybe Pos)

type Rule = MaybeT (RWS Env [String] [String]) Pos

day07a :: Map String Rule :~> Pos
day07a = MkSol mainParse solveA show

day07b :: Map String Rule :~> Pos
day07b = MkSol mainParse solveB show

--------------------------------------------------------------------------------

ruleFor :: String -> Rule
ruleFor key = do
  stack <- get
  let (_, hasCycle) = findCycle stack
  -- [TODO] logging cycles and other error cases.
  -- when hasCycle $ tell ["cycle detected: " ++ intercalate ", " (key : prefix)]
  guard $ not hasCycle
  put $ key : stack
  env <- ask
  pos <- hoistMaybe $ join $ M.lookup key env
  put stack
  return pos
  where
    findCycle = foldr (\s (p, c) -> if s == key then ([], True) else (s : p, c)) ([], False)

atRule :: Pos -> Rule
atRule = pure

fromRule :: Pos -> String -> Rule
fromRule (dx, dy) key = do
  (x, y) <- ruleFor key
  return (x + dx, y + dy)

betweenRule :: String -> String -> Rule
betweenRule a b = do
  (ax, ay) <- ruleFor a
  (bx, by) <- ruleFor b
  return ((ax + bx) `div` 2, (ay + by) `div` 2)

getPos :: String -> Map String Rule -> Maybe Pos
getPos s m = join $ M.lookup s env
  where
    env = fmap (\r -> fst $ evalRWS (runMaybeT r) env []) m

solveA :: Map String Rule -> Maybe Pos
solveA = getPos "SHOVEL"

solveB :: Map String Rule -> Maybe Pos
solveB = getPos "X"

--------------------------------------------------------------------------------

data RuleSpec = AtRule Pos | FromRule Pos String | BetweenRule String String deriving (Show)

specToRule :: RuleSpec -> Rule
specToRule = \case
  AtRule p -> atRule p
  FromRule p k -> fromRule p k
  BetweenRule a b -> betweenRule a b

type Parser = MP.Parsec Void String

mainParse :: String -> Maybe (Map String Rule)
mainParse s = do
  specs <- augmentSpecs <$> MP.parseMaybe parseLines s
  return $ foldl' f M.empty specs
  where
    f m (k, specToRule -> rule) = M.alter (Just . maybe rule (<|> rule)) k m

word :: Parser a -> Parser a
word = L.lexeme MP.hspace

identifier :: Parser String
identifier = word $ MP.many MP.upperChar

parseLines :: Parser [(String, RuleSpec)]
parseLines = MP.many (L.lexeme (void $ MP.optional MP.eol) parseLine) <* MP.eof

parseLine :: Parser (String, RuleSpec)
parseLine = do
  key <- identifier
  _ <- word "is"
  spec <- MP.choice [parseAt, parseFrom, parseBetween]
  return (key, spec)

parsePos :: Parser Pos
parsePos = do
  x <- L.signed MP.space L.decimal
  _ <- ","
  y <- L.signed MP.space L.decimal
  return (x, y)

parseAt :: Parser RuleSpec
parseAt = do
  _ <- word "at"
  AtRule <$> parsePos

parseFrom :: Parser RuleSpec
parseFrom = do
  pos <- word parsePos
  _ <- word "from"
  FromRule pos <$> identifier

parseBetween :: Parser RuleSpec
parseBetween = do
  _ <- word "between"
  a <- identifier
  _ <- word "and"
  BetweenRule a <$> identifier

--------------------------------------------------------------------------------

augmentSpecs :: [(String, RuleSpec)] -> [(String, RuleSpec)]
augmentSpecs = concat . (`evalState` M.empty) . traverse augmentSpec

augmentSpec :: (String, RuleSpec) -> State (Map String [String]) [(String, RuleSpec)]
augmentSpec x@(_, AtRule _) = return [x]
augmentSpec x@(_, FromRule _ _) = return [x]
augmentSpec x@(key, BetweenRule a b) = do
  let btwnKey = mkKey a b
  btwns <- get
  let keys = fromMaybe [] $ M.lookup btwnKey btwns
  put $ M.insert btwnKey (key : keys) btwns
  return $ x : map (\y -> (key, FromRule (0, 0) y)) keys
  where
    mkKey u v = if u < v then u ++ v else v ++ u
