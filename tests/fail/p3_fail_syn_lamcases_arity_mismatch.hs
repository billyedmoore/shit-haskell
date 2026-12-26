{-# LANGUAGE LambdaCase #-}
module Main where

-- `\cases` alternatives must have consistent arity.
badCases :: Int -> Int -> Int
badCases = \cases
  0 0 -> 1
  x   -> x

main :: IO ()
main = print (badCases 1 2)
