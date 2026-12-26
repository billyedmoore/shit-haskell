{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-}
module Main where
type Pair a b = (a, b)
class F1 f where g :: f Int -> Int
instance F1 (Pair Int) where g (x, y) = x + y
main :: IO ()
main = pure ()
