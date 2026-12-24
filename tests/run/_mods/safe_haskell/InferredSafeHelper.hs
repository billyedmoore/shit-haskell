{-# LANGUAGE Haskell2010 #-}
module InferredSafeHelper (doubleSum) where

doubleSum :: [Int] -> Int
doubleSum xs = sum xs * 2
