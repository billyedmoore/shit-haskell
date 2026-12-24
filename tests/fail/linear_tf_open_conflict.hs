{-# LANGUAGE LinearTypes, TypeFamilies #-}
module Main where

type family F a
type instance F (a -> b) = Int
type instance F (a %m -> b) = Bool

main :: IO ()
main = putStrLn "unreachable"
