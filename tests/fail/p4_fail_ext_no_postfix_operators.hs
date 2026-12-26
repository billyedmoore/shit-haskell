{-# LANGUAGE NoPostfixOperators #-}
module Main where
(!) :: Int -> Int
(!) x = x + 1
main :: IO ()
main = print (5 !)
