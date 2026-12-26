{-# LANGUAGE NoLiberalTypeSynonyms #-}
module Main where
type Apply f a = f a
type Id a = a
x :: Apply Id Int
x = 1
main :: IO ()
main = print x
