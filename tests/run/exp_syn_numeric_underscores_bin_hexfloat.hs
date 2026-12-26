{-# LANGUAGE BinaryLiterals, HexFloatLiterals, NumericUnderscores #-}
module Main where
import Data.Word (Word32)

main :: IO ()
main = do
  let b1 = 0b1010_0101 :: Int
      b2 = 0B1111_0000_1111 :: Word32
      h1 = 0xDEAD_BEEF :: Word32
      d1 = 1_000_000 :: Integer
      o1 = 0o77_55 :: Int
      f1 = 0x1.8p+2 :: Double
      f2 = 0x1.4p-1 :: Float
      f3 = 1_000.25_0e+1 :: Double
  print (b1, b2, h1, d1, o1)
  print (f1, f2, f3)
