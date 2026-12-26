{-# LANGUAGE FlexibleInstances #-}
module Main where
class C a where f :: a -> Int
instance C [a] where f _ = 1
instance C [Int] where f _ = 2
main :: IO ()
main = print (f ([1 :: Int]))
