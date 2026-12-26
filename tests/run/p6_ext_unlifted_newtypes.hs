{-# LANGUAGE UnliftedNewtypes, DataKinds, MagicHash, UnboxedTuples, StandaloneKindSignatures #-}
module Main where
import GHC.Exts

type UInt :: TYPE 'IntRep
newtype UInt = UInt Int#

type UPair :: TYPE ('TupleRep '[ 'IntRep, 'DoubleRep ])
newtype UPair = UPair (# Int#, Double# #)

addU :: UInt -> UInt -> UInt
addU (UInt a) (UInt b) = UInt (a +# b)

showUP :: UPair -> (Int, Double)
showUP (UPair (# i, d #)) = (I# i, D# d)

main :: IO ()
main = do
  let UInt r = addU (UInt 17#) (UInt 25#)
  print (I# r)
  print (showUP (UPair (# 9#, 3.5## #)))
