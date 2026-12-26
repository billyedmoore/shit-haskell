{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts
import System.Mem (performGC)

{-# NOINLINE makeMutualClosures #-}
makeMutualClosures :: Int# -> Double# -> Word# -> [Int] -> (Int -> (Int, Double), Int -> (Int, Double))
makeMutualClosures i0 d0 w0 xs =
  let baseS = sum xs
      fA 0 acc = (acc + I# i0 + baseS, D# d0)
      fA n acc = fB (n - 1) (acc + n + fromIntegral (W# w0))
      fB 0 acc = (acc + I# i0 * 2, D# d0 + 1.5)
      fB n acc = fC (n - 1) (acc + n * 2)
      fC 0 acc = (acc + baseS, D# d0 + 2.5)
      fC n acc = fD (n - 1) (acc + n + 3)
      fD 0 acc = (acc, D# d0 + 3.5)
      fD n acc = fA (n - 1) (acc + n + I# i0)
  in (\k -> fA k 0, \k -> fC k 10)

main :: IO ()
main = do
  let (g1, g2) = makeMutualClosures 7# 2.25## 5## [10, 20, 30]
  performGC
  print (map g1 [0..7])
  performGC
  print (map g2 [0..7])
