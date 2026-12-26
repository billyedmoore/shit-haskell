{-# LANGUAGE RankNTypes #-}
module Main where
f :: (forall a. a -> a) -> Int
f g = g 1
bad :: Int
bad = f (\(x :: Int) -> x + 1)
main :: IO ()
main = print bad
