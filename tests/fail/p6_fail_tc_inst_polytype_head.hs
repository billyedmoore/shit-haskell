{-# LANGUAGE RankNTypes, FlexibleInstances #-}
module Main where
class C a where f :: a -> Int
instance C (forall a. a -> a) where f _ = 1
main :: IO ()
main = pure ()
