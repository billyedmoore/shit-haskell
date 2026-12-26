{-# LANGUAGE MagicHash, UnliftedDatatypes, UnliftedNewtypes, UnboxedTuples, UnboxedSums, KindSignatures, DataKinds #-}
module Main where

import GHC.Exts

data UList a :: UnliftedType where
  UNil  :: UList a
  UCons :: a -> UList a -> UList a

newtype UWrap :: TYPE IntRep where
  UWrap :: Int# -> UWrap

sumU :: UList Int -> Int
sumU UNil = 0
sumU (UCons x xs) = x + sumU xs

tagSum :: (# Int# | Bool #) -> Int
tagSum (# n | #) = I# n
tagSum (# | b #) = if b then 1 else 0

unwrapU :: UWrap -> Int
unwrapU (UWrap n) = I# n

main :: IO ()
main = do
  let xs = UCons 10 (UCons 20 (UCons 30 UNil))
  print (sumU xs)
  print (unwrapU (UWrap 99#))
  print (tagSum (# 7# | #), tagSum (# | True #), tagSum (# | False #))
