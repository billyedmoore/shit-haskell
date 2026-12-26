{-# LANGUAGE GADTs #-}
module Main where

import Data.Maybe (fromMaybe)

data Light = Red | Yellow | Green

code :: Light -> Int
code Red    = 1
code Yellow = 2
code Green  = 3

main :: IO ()
main = print (code Red + code Yellow + code Green + fromMaybe 0 (Just 4))
