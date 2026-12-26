{-# LANGUAGE TypeFamilies, FlexibleInstances #-}
module Main where
type family F a
type instance F Int = Bool
class C a where f :: a -> Int
instance C (F Int) where f _ = 1
main :: IO ()
main = pure ()
