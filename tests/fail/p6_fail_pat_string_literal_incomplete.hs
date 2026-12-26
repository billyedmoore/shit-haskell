module Main where
f :: String -> Int
f "a" = 1
f "b" = 2
main :: IO ()
main = print (f "a")
