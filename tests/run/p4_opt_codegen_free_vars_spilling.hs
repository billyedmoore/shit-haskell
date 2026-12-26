{-# LANGUAGE MagicHash #-}
module Main where

import Data.Int (Int64)
import Data.Word (Word64)
import GHC.Exts
import System.Mem (performGC)

{-# NOINLINE makeBigClosure #-}
makeBigClosure
  :: Int -> Int -> Int -> Int -> Int -> Int -> Int
  -> Int -> Int -> Int -> Int -> Int -> Int -> Int
  -> (Int -> Int)
makeBigClosure v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 =
  \x -> x + v1 + v2*2 + v3*3 + v4*4 + v5*5 + v6*6 + v7*7
          + v8*8 + v9*9 + v10*10 + v11*11 + v12*12 + v13*13 + v14*14

{-# NOINLINE spillCalc #-}
spillCalc :: Int64 -> Double -> Word64 -> IO (Int64, Double, Word64)
spillCalc i0 d0 w0 = do
  let i1 = i0 + 11; i2 = i1 * 3; i3 = i2 - 7; i4 = i3 + i0
      d1 = d0 + 1.25; d2 = d1 * 2.0; d3 = d2 - 0.5; d4 = d3 + d0
      w1 = w0 + 17; w2 = w1 * 5; w3 = w2 + w0
  performGC
  pure (i1 + i2 + i3 + i4, d1 + d2 + d3 + d4, w1 + w2 + w3)

main :: IO ()
main = do
  let f = makeBigClosure 1 2 3 4 5 6 7 8 9 10 11 12 13 14
  performGC
  res <- spillCalc 100 2.5 50
  print (f 10, f 20, res)
