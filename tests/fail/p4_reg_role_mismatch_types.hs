module Main where

import Data.Coerce (coerce)

bad :: Bool
bad = coerce (1 :: Int)

main :: IO ()
main = print bad
