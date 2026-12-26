module Main where
f :: Int -> Int
f x | x > 0 = x
main :: IO ()
main = print (f 1)
