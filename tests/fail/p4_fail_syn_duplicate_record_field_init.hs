module Main where

data R = R { a :: Int, b :: Int }

bad :: R
bad = R { a = 1, a = 2, b = 3 }

main :: IO ()
main = print (a bad)
