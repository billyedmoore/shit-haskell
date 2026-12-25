{-# LANGUAGE RoleAnnotations #-}
module Main where

import Data.Coerce (coerce)

newtype Age = Age Int deriving Show

type role NomBox nominal
data NomBox a = NomBox a deriving Show

bad :: NomBox Int
bad = coerce (NomBox (Age 5))

main :: IO ()
main = print bad
