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

a = eof *> lift get <|> do
  d <- lift ask
  char 'a'
  lift (modify' (+ d))
  b
b = eof *> lift get <|> do
  d <- lift ask
  char 'b'
  lift (modify' (+ d))
  c
c = eof *> lift get <|> do
  d <- lift ask
  char 'c'
  lift (modify' (+ d))
  e
e = eof *> lift get <|> do
  d <- lift ask
  char 'd'
  lift (modify' (+ d))
  f
f = eof *> lift get <|> do
  d <- lift ask
  char 'e'
  lift (modify' (+ d))
  g
g = eof *> lift get <|> do
  d <- lift ask
  char 'f'
  lift (modify' (+ d))
  h
h = eof *> lift get <|> do
  d <- lift ask
  char 'g'
  lift (modify' (+ d))
  i
i = eof *> lift get <|> do
  d <- lift ask
  char 'h'
  lift (modify' (+ d))
  a

runParserStack :: Monad m => Int -> Int -> String -> m (Either ParseError Int, Int)
runParserStack delta initial input =
  runStateT (runReaderT (runParserT parseInput () "" input) delta) initial

main :: IO ()
main = do
  runParserStack 3 1 "abcdefghab" >>= print
  print (runIdentity (runParserStack 2 5 "abc"))
