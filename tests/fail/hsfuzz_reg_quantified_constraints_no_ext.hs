{-# LANGUAGE RankNTypes, FlexibleContexts #-}
module Main where

class (forall a. Eq a => Eq (f a)) => Eq1 f

main :: IO ()
main = putStrLn "should not compile"
