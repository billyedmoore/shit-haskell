module Main where
f :: Int -> Int
f x = let x = 2 in x
main :: IO ()
main = print (f 1)
