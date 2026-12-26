module Main where

import Data.List

unusedTop :: Int
unusedTop = 10

f :: Bool -> Int -> Int
f True  unusedArg = 1
f False _         = 2

main :: IO ()
main = print (f True 0)
