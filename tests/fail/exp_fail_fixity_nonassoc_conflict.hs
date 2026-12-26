module Main where
bad :: Bool
bad = (1 :: Int) == 2 == True
main :: IO ()
main = print bad
