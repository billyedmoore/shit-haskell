module Main where
bad :: Show a => Int
bad = 42
main :: IO ()
main = print bad
