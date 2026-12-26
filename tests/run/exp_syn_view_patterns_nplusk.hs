{-# LANGUAGE NPlusKPatterns, ViewPatterns #-}
module Main where

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib (n + 2) = fib (n + 1) + fib n
fib _ = -1

splitHead :: [a] -> Maybe (a, [a])
splitHead [] = Nothing
splitHead (x:xs) = Just (x, xs)

sumTwo :: [Int] -> Int
sumTwo (splitHead -> Just (a, splitHead -> Just (b, _))) = a + b
sumTwo (splitHead -> Just (a, _)) = a
sumTwo _ = 0

main :: IO ()
main = do
  print (map fib [0..8])
  print (sumTwo [10, 20, 30], sumTwo [7], sumTwo [])
