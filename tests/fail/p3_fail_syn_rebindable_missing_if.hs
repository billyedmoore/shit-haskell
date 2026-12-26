{-# LANGUAGE RebindableSyntax #-}
module Main where
import Prelude (Bool(..), IO, Int, fromInteger, print)

-- RebindableSyntax requires `ifThenElse` to be in scope for `if ... then ... else ...`.
main :: IO ()
main = print (if True then (1 :: Int) else (2 :: Int))
