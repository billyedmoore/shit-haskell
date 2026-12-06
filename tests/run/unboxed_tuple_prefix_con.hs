{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts

mkPair :: Int# -> Int# -> (#,#) Int# Int#
mkPair = (#,#)

sumPair :: (#,#) Int# Int# -> Int
sumPair ((#,#) a b) = I# (a +# b)

mkTriple :: Int# -> Int# -> Int# -> (#,,#) Int# Int# Int#
mkTriple = (#,,#)

sumTriple :: (#,,#) Int# Int# Int# -> Int
sumTriple ((#,,#) a b c) = I# (a +# b +# c)

main :: IO ()
main = do
  print (sumPair (mkPair 10# 32#))
  print (sumTriple (mkTriple 1# 2# 3#))
