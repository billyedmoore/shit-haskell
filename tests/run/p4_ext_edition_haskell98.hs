{-# LANGUAGE Haskell98 #-}
module Main where

-- Haskell98 enables NPlusKPatterns and NondecreasingIndentation
fact :: Int -> Int
fact 0 = 1
fact (n + 1) = (n + 1) * fact n

nested :: IO Int
nested = do
  x <- return 10
  do
  return (x + fact 5)

main :: IO ()
main = nested >>= print
