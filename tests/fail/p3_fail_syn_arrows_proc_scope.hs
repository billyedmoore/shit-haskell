{-# LANGUAGE Arrows #-}
module Main where
import Control.Arrow

-- Using a proc-bound variable `x` on the LEFT of `-<` (not `-<<`) is a scoping error.
badArrow :: Arrow a => a Int Int
badArrow = proc x -> do
  y <- arr (+ x) -< x
  returnA -< y

main :: IO ()
main = print (badArrow (5 :: Int))
