{-# LANGUAGE NPlusKPatterns #-}
module Main where

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib (n + 2) = fib (n + 1) + fib n
fib _ = -1

main :: IO ()
main = print (map fib [-1, 0, 1, 2, 5, 8])
