module Main where

{- outer {- nested {- deep -} still comment -} done -}

-- line comment ending before code
(-->) :: Int -> Int -> Int
a --> b = a * 10 + b
infixl 6 -->

--- triple-dash is still a line comment, whereas ---> is an operator
(--->) :: Int -> Int -> Int
a ---> b = a + b * 100
infixl 6 --->

main :: IO ()
main = do
  print (3 --> 4 {- inline {- nested -} comment -} ---> 2)
  print (1 {- a -} + {- b {- c -} d -} 2)
