{-# LANGUAGE MagicHash, UnboxedSums, UnboxedTuples, UnliftedDatatypes, UnliftedNewtypes #-}
module Main where

import GHC.Exts

data UBox :: UnliftedType where
  UBox :: Int# -> Int# -> UBox

newtype UWrap :: TYPE IntRep where
  UWrap :: Int# -> UWrap

mkPair :: Int# -> (# (# Int# | Bool #), UBox #)
mkPair n =
  case n ># 0# of
    1# -> (# (# n *# 2# | #), UBox n (n +# 1#) #)
    _  -> (# (# | True #), UBox 0# n #)

unwrapSum :: (# (# Int# | Bool #), UBox #) -> Int
unwrapSum (# s, UBox a b #) =
  let !(UWrap w) = UWrap (a +# b)
  in case s of
       (# x | #) -> I# (x +# w)
       (# | flag #) -> if flag then I# (w +# 100#) else I# w

main :: IO ()
main = do
  print (unwrapSum (mkPair 5#))
  print (unwrapSum (mkPair (-3#)))
