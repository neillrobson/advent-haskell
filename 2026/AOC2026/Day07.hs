{-# LANGUAGE DerivingVia #-}

module AOC2026.Day07 (day07a, day07b) where

import Control.Applicative (asum)
import Control.Monad (guard, void, when)
import Control.Monad.RWS (MonadReader (ask), MonadState (get, put), MonadTrans (lift), MonadWriter (tell), RWS, RWST (RWST), evalRWS)
import Control.Monad.State (State, evalState)
import Control.Monad.Trans.Maybe (MaybeT (MaybeT, runMaybeT), hoistMaybe)
import Core ((:~>) (MkSol))
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Monoid (Alt (Alt))
import Data.Void (Void)
import qualified Text.Megaparsec as MP
import qualified Text.Megaparsec.Char as MP
import qualified Text.Megaparsec.Char.Lexer as L

type Pos = (Int, Int)

newtype Rule = Rule (MonadStack Pos) deriving (Semigroup, Monoid) via (Alt MonadStack Pos)

type Env = Map String [RuleSpec]

type MonadStack = MaybeT (RWS Env [String] [String])

day07a :: Env :~> Pos
day07a = MkSol mainParse solveA show

day07b :: Env :~> Pos
day07b = MkSol mainParse solveB show

--------------------------------------------------------------------------------

ruleFor :: String -> MonadStack Pos
ruleFor key = do
  stack <- get
  let (prefix, hasCycle) = findCycle stack
  when hasCycle $ tell ["cycle detected: " ++ intercalate ", " (key : prefix)]
  guard $ not hasCycle
  put $ key : stack
  env <- ask
  (Rule rule) <- specsToRule <$> hoistMaybe (M.lookup key env)
  pos <- rule
  put stack
  return pos
  where
    findCycle = foldr (\s (p, c) -> if s == key then ([], True) else (s : p, c)) ([], False)

atRule :: Pos -> Rule
atRule = Rule . pure

fromRule :: Pos -> String -> Rule
fromRule (dx, dy) key = Rule $ do
  (x, y) <- ruleFor key
  return (x + dx, y + dy)

betweenRule :: String -> String -> Rule
betweenRule a b = Rule $ do
  (ax, ay) <- ruleFor a
  (bx, by) <- ruleFor b
  return ((ax + bx) `div` 2, (ay + by) `div` 2)

beyondRule :: String -> String -> Rule
beyondRule a m = Rule $ do
  (ax, ay) <- ruleFor a
  (mx, my) <- ruleFor m
  return (2 * mx - ax, 2 * my - ay)

beyondFromRule :: String -> String -> String -> Rule
beyondFromRule a m b = bfr1 a m b <> bfr2 a m b

bfr1 :: String -> String -> String -> Rule
bfr1 a m b = Rule $ do
  (mx, my) <- ruleFor m
  env <- ask
  specs <- hoistMaybe $ M.lookup a env
  (dx, dy) <- hoistMaybe $ asum $ map (getDistFrom b) specs
  return (mx + dx `div` 2, my + dy `div` 2)
  where
    getDistFrom x (FromRule d y) = if x == y then Just d else Nothing
    getDistFrom _ _ = Nothing

bfr2 :: String -> String -> String -> Rule
bfr2 a m b = Rule $ do
  (bx, by) <- ruleFor b
  env <- ask
  specs <- hoistMaybe $ M.lookup a env
  (dx, dy) <- hoistMaybe $ asum $ map (getDistFrom m) specs
  return (bx + 2 * dx, by + 2 * dy)
  where
    getDistFrom x (FromRule d y) = if x == y then Just d else Nothing
    getDistFrom _ _ = Nothing

getPos :: String -> Env -> Maybe Pos
getPos key env = do
  (Rule rule) <- specsToRule <$> M.lookup key env
  fst $ evalRWS (runMaybeT rule) env []

debugPos :: String -> Maybe Env -> IO ()
debugPos key menv = void $ runMaybeT $ do
  env <- hoistMaybe menv
  (Rule rule) <- hoistMaybe $ specsToRule <$> M.lookup key env
  let (mpos, logs) = evalRWS (runMaybeT rule) env []
  lift $ putStrLn $ unlines logs
  lift $ print mpos

solveA :: Env -> Maybe Pos
solveA = getPos "SHOVEL"

solveB :: Env -> Maybe Pos
solveB = getPos "X"

--------------------------------------------------------------------------------

data RuleSpec
  = AtRule Pos
  | FromRule Pos String
  | BetweenRule String String
  | BeyondRule String String
  | BeyondFromRule String String String
  deriving (Show)

specsToRule :: [RuleSpec] -> Rule
specsToRule = mconcat . map specToRule

specToRule :: RuleSpec -> Rule
specToRule = \case
  AtRule p -> atRule p
  FromRule p k -> fromRule p k
  BetweenRule a b -> betweenRule a b
  BeyondRule a m -> beyondRule a m
  BeyondFromRule a m b -> beyondFromRule a m b

type Parser = MP.Parsec Void String

mainParse :: String -> Maybe Env
mainParse s = do
  specs <- augmentSpecs <$> MP.parseMaybe parseLines s
  return $ foldl' f M.empty specs
  where
    f m (k, spec) = M.alter (Just . maybe [spec] (spec :)) k m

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
augmentSpec x@(k, FromRule (u, v) j) = return [x, (j, FromRule (-u, -v) k)]
augmentSpec x@(m, BetweenRule a b) = do
  let keyPairs = [(m, mkKey a b), (a, mkKey m b), (b, mkKey m a)]
  fromRules <- concat <$> traverse (uncurry genFromRules) keyPairs
  let beyondRules = [(a, BeyondRule b m), (b, BeyondRule a m), (a, BeyondFromRule a m b), (b, BeyondFromRule b m a)]
  return $ x : (fromRules ++ beyondRules)
  where
    mkKey u v = if u < v then u ++ v else v ++ u
augmentSpec x = return [x]

genFromRules :: String -> String -> State (Map String [String]) [(String, RuleSpec)]
genFromRules key btwnKey = do
  btwns <- get
  let keys = fromMaybe [] $ M.lookup btwnKey btwns
  put $ M.insert btwnKey (key : keys) btwns
  return $ concatMap (\y -> [(key, FromRule (0, 0) y), (y, FromRule (0, 0) key)]) keys
