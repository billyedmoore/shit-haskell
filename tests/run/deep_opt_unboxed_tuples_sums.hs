{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
module Main where

import GHC.Exts

{-# NOINLINE mkPair #-}
mkPair :: Int# -> Int# -> (# Int#, Int# #)
mkPair a b = (# a +# b, a -# b #)

{-# NOINLINE mkTriple #-}
mkTriple :: Int# -> Double# -> String -> (# Int#, Double#, String #)
mkTriple n d s = (# n *# 3#, d +## 0.5##, s ++ "!" #)

{-# NOINLINE mkQuad #-}
mkQuad :: Int# -> Word# -> Double# -> Bool -> (# Int#, Word#, Double#, Bool #)
mkQuad a w d b = (# a +# 1#, plusWord# w 2##, d *## 2.0##, not b #)

type Sum2 = (# Int# | String #)
type Sum3 = (# Int# | Double# | String #)
type Sum4 = (# Int# | Word# | Double# | String #)

{-# NOINLINE mkSum2 #-}
mkSum2 :: Int -> Sum2
mkSum2 k
  | even k    = case k of I# n -> (# n *# 10# | #)
  | otherwise = (# | "odd:" ++ show k #)

{-# NOINLINE mkSum3 #-}
mkSum3 :: Int -> Sum3
mkSum3 k = case k `mod` 3 of
  0 -> case k of I# n -> (# n | | #)
  1 -> case fromIntegral k * 0.25 of D# d -> (# | d | #)
  _ -> (# | | "s3:" ++ show k #)

{-# NOINLINE mkSum4 #-}
mkSum4 :: Int -> Sum4
mkSum4 k = case k `mod` 4 of
  0 -> case k of I# n -> (# n | | | #)
  1 -> case (fromIntegral k :: Word) of W# w -> (# | w | | #)
  2 -> case fromIntegral k * 0.5 of D# d -> (# | | d | #)
  _ -> (# | | | "s4:" ++ show k #)

showSum2 :: Sum2 -> String
showSum2 (# n | #) = "I:" ++ show (I# n)
showSum2 (# | s #) = "S:" ++ s

showSum3 :: Sum3 -> String
showSum3 (# n | | #) = "I:" ++ show (I# n)
showSum3 (# | d | #) = "D:" ++ show (D# d)
showSum3 (# | | s #) = "S:" ++ s

showSum4 :: Sum4 -> String
showSum4 (# n | | | #) = "I:" ++ show (I# n)
showSum4 (# | w | | #) = "W:" ++ show (W# w)
showSum4 (# | | d | #) = "D:" ++ show (D# d)
showSum4 (# | | | s #) = "S:" ++ s

main :: IO ()
main = do
  case mkPair 17# 5# of
    (# p1, p2 #) -> print (I# p1, I# p2)
  case mkTriple 6# 2.25## "tri" of
    (# t1, t2, t3 #) -> print (I# t1, D# t2, t3)
  case mkQuad 9# 40## 1.25## True of
    (# q1, q2, q3, q4 #) -> print (I# q1, W# q2, D# q3, q4)
  print [showSum2 (mkSum2 k) | k <- [0 .. 5]]
  print [showSum3 (mkSum3 k) | k <- [0 .. 5]]
  print [showSum4 (mkSum4 k) | k <- [0 .. 7]]
