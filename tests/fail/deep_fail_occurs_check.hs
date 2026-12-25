module Main where

bad :: a -> [a]
bad x = [x, bad x]

main :: IO ()
main = print (length (bad (1 :: Int)))
