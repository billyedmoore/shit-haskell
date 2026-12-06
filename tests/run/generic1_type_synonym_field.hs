{-# LANGUAGE DeriveGeneric #-}
module Main where

import GHC.Generics

type ForestF a b = [b]
type ConstInt a b = Int
type NestedF b = Maybe [b]

data TreeF a b = NodeF a (ForestF a b) (ConstInt a b) (NestedF b)
  deriving (Eq, Show, Generic1)

main :: IO ()
main = do
  let t = NodeF "root" [1 :: Int, 2, 3] 99 (Just [4, 5])
  print (to1 (from1 t) == t)
  print (to1 (from1 t) :: TreeF String Int)
