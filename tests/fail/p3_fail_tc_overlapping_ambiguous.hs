{-# LANGUAGE FlexibleInstances #-}
module Main where

class C a where
  cval :: a -> Int

instance C a where
  cval _ = 1

instance C Int where
  cval n = n

-- Illegal: overlapping instances without OVERLAPPING/OVERLAPPABLE pragma.
main :: IO ()
main = print (cval (5 :: Int))
