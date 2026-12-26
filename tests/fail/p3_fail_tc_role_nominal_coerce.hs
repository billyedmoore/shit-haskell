{-# LANGUAGE RoleAnnotations #-}
module Main where

import Data.Coerce (coerce)

type role Box nominal
data Box a = Box a deriving (Show)

newtype Age = Age Int deriving (Show)

-- Illegal: Box has nominal role so Box Int is not Coercible to Box Age.
bad :: Box Int -> Box Age
bad = coerce

main :: IO ()
main = print (bad (Box 1))
