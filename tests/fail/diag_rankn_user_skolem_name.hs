{-# LANGUAGE RankNTypes #-}
module Main where

apply :: (forall item. item -> item) -> Int
apply g = g 1

bad :: Int
bad = apply (\x -> x + (1 :: Int))

main :: IO ()
main = print bad
