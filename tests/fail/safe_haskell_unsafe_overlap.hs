{-# LANGUAGE Haskell2010, Safe, FlexibleInstances #-}
module Main where

import OverlapBase

instance {-# OVERLAPPING #-} Tag [Int] where
  tag _ = 2

main :: IO ()
main = print (tag ([1] :: [Int]))
