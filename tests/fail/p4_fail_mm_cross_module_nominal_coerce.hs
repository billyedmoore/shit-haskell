module Main where

import Data.Coerce (coerce)
import NomMod

newtype Age = Age Int deriving Show

bad :: NomBox Int -> NomBox Age
bad = coerce

main :: IO ()
main = print (bad (NomBox 1))
