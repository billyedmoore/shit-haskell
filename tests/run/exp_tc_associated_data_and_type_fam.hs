{-# LANGUAGE GADTs, TypeFamilies #-}
module Main where

class Container c where
  type Elem c
  type Elem c = Int
  data Storage c
  mkStore :: [Elem c] -> Storage c
  toListStore :: Storage c -> [Elem c]

instance Container () where
  data Storage () where
    IntStore :: [Int] -> Storage ()
  mkStore = IntStore
  toListStore (IntStore xs) = xs

instance Container Bool where
  type Elem Bool = String
  data Storage Bool where
    StrStore :: [String] -> Storage Bool
  mkStore = StrStore
  toListStore (StrStore xs) = xs

main :: IO ()
main = do
  let s1 = mkStore [1, 2, 3] :: Storage ()
      s2 = mkStore ["a", "b"] :: Storage Bool
  print (toListStore s1)
  print (toListStore s2)
