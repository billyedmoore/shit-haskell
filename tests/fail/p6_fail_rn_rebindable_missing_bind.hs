{-# LANGUAGE RebindableSyntax #-}
module Main where
import Prelude hiding ((>>=), (>>))
main :: IO ()
main = do
  x <- pure (1 :: Int)
  print x
