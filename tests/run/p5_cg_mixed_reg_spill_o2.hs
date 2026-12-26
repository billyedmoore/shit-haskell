{-# LANGUAGE MagicHash, BangPatterns #-}
module Main where

import GHC.Exts
import System.Mem (performGC)

{-# NOINLINE opaqueCall #-}
opaqueCall :: Int -> IO Int
opaqueCall n = do
  performGC
  pure (n * 3 + 1)

{-# NOINLINE heavySpill #-}
heavySpill :: Bool -> Int# -> Word# -> Double# -> Float# -> [Int] -> IO (Int, Word, Double, Float, Int)
heavySpill flag i0 w0 d0 f0 xs0 = do
  let i1 = i0 +# 1#
      i2 = i1 +# 2#
      i3 = i2 *# 3#
      w1 = w0 `plusWord#` 5##
      w2 = w1 `timesWord#` 2##
      w3 = w2 `plusWord#` 7##
      d1 = d0 +## 1.25##
      d2 = d1 *## 2.0##
      d3 = d2 -## 0.5##
      f1 = f0 `plusFloat#` 0.5#
      f2 = f1 `timesFloat#` 3.0#
      xs1 = map (+ 1) xs0
      xs2 = map (* 2) xs1
  k1 <- opaqueCall (I# i2 + length xs1)
  k2 <- if flag
        then opaqueCall (I# i3 + fromIntegral (W# w2))
        else opaqueCall (I# i1 + length xs2)
  let totalI = I# (i0 +# i1 +# i2 +# i3) + k1 + k2
      totalW = W# (w0 `plusWord#` w1 `plusWord#` w2 `plusWord#` w3)
      totalD = D# (d0 +## d1 +## d2 +## d3)
      totalF = F# (f0 `plusFloat#` f1 `plusFloat#` f2)
      totalL = sum xs0 + sum xs1 + sum xs2
  pure (totalI, totalW, totalD, totalF, totalL)

main :: IO ()
main = do
  r1 <- heavySpill True  10# 20## 1.5## 2.25# [1, 2, 3, 4]
  r2 <- heavySpill False 7#  13## 3.0## 1.75# [5, 6, 7]
  print r1
  print r2
