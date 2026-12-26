{-# LANGUAGE NondecreasingIndentation #-}
module Main where

run :: IO Int
run = do
  a <- return 10
  do
  b <- return 32
  return (a + b)

main :: IO ()
main = run >>= print
