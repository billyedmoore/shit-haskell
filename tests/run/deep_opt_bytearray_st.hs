{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import Data.Bits (finiteBitSize)
import GHC.Exts
import GHC.ST (ST (..), runST)

data FrozenArr = FrozenArr ByteArray#
data MutArr s = MutArr (MutableByteArray# s)

intBytes :: Int
intBytes = finiteBitSize (0 :: Int) `div` 8

newArr :: Int -> ST s (MutArr s)
newArr n = ST $ \s0 ->
  case n * intBytes of
    I# bytes -> case newByteArray# bytes s0 of
      (# s1, mba #) -> (# s1, MutArr mba #)

writeArr :: MutArr s -> Int -> Int -> ST s ()
writeArr (MutArr mba) (I# i) (I# v) = ST $ \s0 ->
  case writeIntArray# mba i v s0 of
    s1 -> (# s1, () #)

readArr :: MutArr s -> Int -> ST s Int
readArr (MutArr mba) (I# i) = ST $ \s0 ->
  case readIntArray# mba i s0 of
    (# s1, v #) -> (# s1, I# v #)

freezeArr :: MutArr s -> ST s FrozenArr
freezeArr (MutArr mba) = ST $ \s0 ->
  case unsafeFreezeByteArray# mba s0 of
    (# s1, ba #) -> (# s1, FrozenArr ba #)

copySlice :: FrozenArr -> Int -> MutArr s -> Int -> Int -> ST s ()
copySlice (FrozenArr src) srcIdx (MutArr dst) dstIdx count = ST $ \s0 ->
  case (srcIdx * intBytes, dstIdx * intBytes, count * intBytes) of
    (I# sOff, I# dOff, I# len) ->
      case copyByteArray# src sOff dst dOff len s0 of
        s1 -> (# s1, () #)

indexArr :: FrozenArr -> Int -> Int
indexArr (FrozenArr ba) (I# i) = I# (indexIntArray# ba i)

arrLen :: FrozenArr -> Int
arrLen (FrozenArr ba) = I# (sizeofByteArray# ba) `div` intBytes

main :: IO ()
main = do
  let (len1, vals1, len2, vals2, midSum) = runST $ do
        m1 <- newArr 10
        mapM_ (\i -> writeArr m1 i (i * i + 3)) [0 .. 9]
        v4 <- readArr m1 4
        v7 <- readArr m1 7
        f1 <- freezeArr m1
        m2 <- newArr 6
        -- Copy elements [2..7] from f1 into m2 [0..5]
        copySlice f1 2 m2 0 6
        writeArr m2 0 999
        f2 <- freezeArr m2
        pure
          ( arrLen f1
          , [indexArr f1 i | i <- [0 .. 9]]
          , arrLen f2
          , [indexArr f2 i | i <- [0 .. 5]]
          , v4 + v7
          )
  print (len1, vals1)
  print (len2, vals2)
  print midSum
