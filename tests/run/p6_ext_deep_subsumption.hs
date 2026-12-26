{-# LANGUAGE DeepSubsumption, RankNTypes #-}
module Main where

foo :: Int -> (forall a. a -> a)
foo _ x = x

use :: (Int -> Int -> Int) -> Int
use g = g 10 20

main :: IO ()
main = print (use foo)
