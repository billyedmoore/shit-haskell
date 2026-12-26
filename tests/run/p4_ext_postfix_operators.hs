{-# LANGUAGE PostfixOperators #-}
module Main where

(!) :: Int -> Int
(!) n = product [1..n]

main :: IO ()
main = print ((5 !), (0 !), (6 !))
