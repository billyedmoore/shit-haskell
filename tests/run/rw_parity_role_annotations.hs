{-# LANGUAGE RoleAnnotations, ScopedTypeVariables #-}
module Main where

import Data.Coerce (coerce)

newtype Age = Age Int deriving (Eq, Show)

type role RepBox representational
data RepBox a = RepBox a Int deriving (Eq, Show)

type role NomBox nominal
data NomBox a = NomBox a deriving (Eq, Show)

type role PhanBox phantom
data PhanBox a = PhanBox String deriving (Eq, Show)

main :: IO ()
main = do
  let r1 = RepBox (Age 30) 1
      r2 = coerce r1 :: RepBox Int
      rs = [RepBox (Age 10) 1, RepBox (Age 20) 2]
      rs' = coerce rs :: [RepBox Int]
      p1 = PhanBox "tag" :: PhanBox Int
      p2 = coerce p1 :: PhanBox String
      n1 = NomBox (Age 55)
  print (r1, r2)
  print rs'
  print (p1, p2)
  print n1
