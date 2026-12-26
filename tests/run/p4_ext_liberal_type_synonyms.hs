{-# LANGUAGE LiberalTypeSynonyms, RankNTypes #-}
module Main where

type Apply f a = f a
type Id a = a
type Poly = forall a. a -> a

val :: Apply Id Poly
val x = x

main :: IO ()
main = print (val (42 :: Int), val "hi")
