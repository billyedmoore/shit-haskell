module Main where
f :: Int -> Int
f (-1) = 1
f (-1) = 2
f _ = 3
main :: IO ()
main = print (f (-1))
