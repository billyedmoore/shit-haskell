module Main (main) where

calc :: Int -> Int
calc 0 = 1
calc n = n * calc (n - 1)

main :: IO ()
main = print (calc 6)
