{-# LANGUAGE UnliftedDatatypes, StandaloneKindSignatures, BangPatterns #-}
module Main where
import Data.Kind (Type)
import GHC.Exts

type UList :: Type -> UnliftedType
data UList a = UNil | UCons a (UList a)

fromListU :: [a] -> UList a
fromListU []     = UNil
fromListU (x:xs) = UCons x (fromListU xs)

sumU :: UList Int -> Int
sumU UNil = 0
sumU (UCons x xs) = x + sumU xs

main :: IO ()
main = do
  let !u = fromListU [1..20]
  print (sumU u)
