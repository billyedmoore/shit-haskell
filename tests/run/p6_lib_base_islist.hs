{-# LANGUAGE OverloadedLists, TypeFamilies #-}
module Main where
import GHC.IsList

data Bag a = Bag Int [a] deriving (Show, Eq)

instance IsList (Bag a) where
  type Item (Bag a) = a
  fromList xs = Bag (length xs) xs
  fromListN n xs = Bag n xs
  toList (Bag _ xs) = xs

main :: IO ()
main = do
  let b :: Bag Int
      b = [10, 20, 30, 40]
  print b
  print (toList b)
  print (fromListN 3 [1, 2, 3 :: Int] :: Bag Int)
