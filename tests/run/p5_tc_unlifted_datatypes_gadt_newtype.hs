{-# LANGUAGE UnliftedDatatypes, UnliftedNewtypes, MagicHash, GADTs,
             StandaloneKindSignatures, BangPatterns #-}
module Main where

import Data.Kind (Type)
import GHC.Exts

type UList :: Type -> UnliftedType
data UList a = UNil | UCons a (UList a)

type UInt :: TYPE IntRep
newtype UInt = UInt Int#

addUInt :: UInt -> UInt -> UInt
addUInt (UInt a) (UInt b) = UInt (a +# b)

sumUList :: UList Int -> Int#
sumUList UNil = 0#
sumUList (UCons (I# x) xs) = x +# sumUList xs

main :: IO ()
main = do
  let !ul = UCons 10 (UCons 20 (UCons 30 UNil))
      !(UInt u) = addUInt (UInt 17#) (UInt 25#)
  print (I# (sumUList ul), I# u)
