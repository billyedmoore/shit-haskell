module Main where

import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Numeric.Natural (Natural)

bits :: Double -> Word64
bits = castDoubleToWord64

edgeInts :: [Integer]
edgeInts =
  [ 0, 1, -1
  , 2^53, 2^53 + 1, 2^53 + 2, 2^53 + 3
  , 2^64, 2^64 + 1, 2^64 + 2^11, 2^64 + 2^11 + 1, -(2^64 + 2^11 + 1)
  , 2^65 + 2^12, 2^65 + 2^12 + 1, 2^65 + 2^12 - 1
  , 2^100 + 2^47 + 1, -(2^100 + 2^47 + 1)
  , 2^1023
  , 2^1024 - 2^971 - 1
  , 2^1024 - 2^971
  , 2^1024 - 2^970 - 1
  , 2^1024 - 2^970
  , 2^1024 - 1
  , 2^1024, -(2^1024)
  , 2^1088, 2^2000
  ]

main :: IO ()
main = do
  print [ bits (fromInteger n) | n <- edgeInts ]
  print [ bits (fromIntegral (fromInteger (abs n) :: Natural)) | n <- edgeInts ]
