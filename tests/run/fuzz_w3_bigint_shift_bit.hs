module Main where

import Data.Bits (shiftR, testBit)

main :: IO ()
main = do
  let xs :: [Integer]
      xs =
        [ 0, 1, -1, 2, -2, 3, -3, 4, -4, 5, -5
        , 2^32, -(2^32), -(2^32) - 1, -(2^32) + 1
        , 2^64, -(2^64), -(2^64) - 1, -(2^64) + 1
        , 2^100, -(2^100), -(2^100) - 1, -(2^100) + 1
        ]
  -- Multi-limb shiftR across limb boundaries
  print [ [ shiftR x s | s <- [0, 1, 31, 32, 33, 63, 64, 65, 99, 100, 101] ] | x <- xs ]
  -- Huge shiftR and testBit must finish in O(1) without allocating huge divisors/buffers
  print [ (shiftR x 10000000, testBit x 10000000) | x <- xs ]
  -- Multi-limb two's-complement testBit across borrow/non-borrow boundaries
  print [ [ testBit x b | b <- [0, 1, 2, 31, 32, 33, 63, 64, 65, 99, 100, 101] ] | x <- xs ]
