{-# LANGUAGE RoleAnnotations #-}
module Main where

import Data.Coerce (coerce)

type role Phant nominal
data Phant a = Phant Int deriving Show

bad :: Phant Bool
bad = coerce (Phant 9 :: Phant Int)

main :: IO ()
main = print bad
