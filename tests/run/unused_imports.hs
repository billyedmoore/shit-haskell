module Main (module Data.Char, main) where

import Data.Char (isDigit)
import Data.List (nub, sort, map)
import Data.Maybe ()
import qualified Data.Tuple as T

main :: IO ()
main = print (nub [1, 1, 2 :: Int], isDigit '7', map (+ (1 :: Int)) [1, 2])
