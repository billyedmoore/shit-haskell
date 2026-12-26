{-# LANGUAGE TypeFamilies, TypeFamilyDependencies #-}
module Main where

type family F a = r | r -> a
type instance F Int  = Bool
type instance F Char = Bool

main :: IO ()
main = pure ()
