module Main where

sumPairs :: [Int] -> Int -> Int
sumPairs [] acc = acc
sumPairs [x] acc = acc + x
sumPairs (x:y:xs) acc = sumPairs xs (acc + x * y)

main :: IO ()
main = print (sumPairs [1..100] 0, sumPairs [1..99] 0)
