{-# LANGUAGE DeriveGeneric, DeriveFunctor, TypeOperators, FlexibleContexts #-}
module Main where
import GHC.Generics

newtype Meters = Meters Int deriving (Show, Eq, Generic)
data Tree a = Leaf a | Branch (Tree a) (Tree a) deriving (Show, Eq, Functor, Generic, Generic1)

isNT :: (Generic a, Rep a ~ M1 D d f, Datatype d) => a -> Bool
isNT x = isNewtype (from x)

main :: IO ()
main = do
  let m = Meters 42
      t = Branch (Leaf (1 :: Int)) (Branch (Leaf 2) (Leaf 3))
  print (isNT m, to (from m) == m)
  print (to (from t) == t)
  print (to1 (from1 t) == t)
