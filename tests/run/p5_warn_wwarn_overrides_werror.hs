module Main where

import Data.Maybe

deadNoSig = 42 :: Int

main :: IO ()
main = print (1 + 2 :: Int)
