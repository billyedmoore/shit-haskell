module Main (main) where

f :: Int -> Int
f unusedParam = 7

main :: IO ()
main = print (f 1)
