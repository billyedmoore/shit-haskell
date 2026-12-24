{-# LANGUAGE Haskell2010, Safe, FlexibleInstances #-}
module Main where

import OverlapBase
import OverlapTrustworthy

instance TagO [Int] where
  tagO _ = 20

main :: IO ()
main = do
  print (tag ([1] :: [Int]))
  print (tagO ([1] :: [Int]))
