{-# LANGUAGE NoMonomorphismRestriction #-}

import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Functor.Identity
import Text.Parsec

type Parser m = ParsecT String () (ReaderT Int (StateT Int m))

-- Leave the members unsigned so they share one inferred dictionary context. The
-- group is large enough for hsc to give it a shared tuple of parsers.
parseInput :: Monad m => Parser m Int
parseInput = a

a = eof *> get <|> do
  d <- ask
  char 'a'
  modify' (+ d)
  b
b = eof *> get <|> do
  d <- ask
  char 'b'
  modify' (+ d)
  c
c = eof *> get <|> do
  d <- ask
  char 'c'
  modify' (+ d)
  e
e = eof *> get <|> do
  d <- ask
  char 'd'
  modify' (+ d)
  f
f = eof *> get <|> do
  d <- ask
  char 'e'
  modify' (+ d)
  g
g = eof *> get <|> do
  d <- ask
  char 'f'
  modify' (+ d)
  h
h = eof *> get <|> do
  d <- ask
  char 'g'
  modify' (+ d)
  i
i = eof *> get <|> do
  d <- ask
  char 'h'
  modify' (+ d)
  a

runParserStack :: Monad m => Int -> Int -> String -> m (Either ParseError Int, Int)
runParserStack delta initial input =
  runStateT (runReaderT (runParserT parseInput () "" input) delta) initial

main :: IO ()
main = do
  runParserStack 3 1 "abcdefghab" >>= print
  print (runIdentity (runParserStack 2 5 "abc"))
