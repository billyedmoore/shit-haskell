{-# LANGUAGE OverloadedLists, TypeFamilies #-}
module Main where
import GHC.IsList

newtype Rev a = Rev [a] deriving (Show, Eq)

instance IsList (Rev a) where
  type Item (Rev a) = a
  fromList = Rev . reverse
  toList (Rev xs) = reverse xs

matchRev :: Rev Int -> Int
matchRev [a, b, c] = a + b * 10 + c * 100
matchRev _         = -1

main :: IO ()
main = do
  let r :: Rev Int
      r = [1, 2, 3]
  print r
  print (matchRev r)
