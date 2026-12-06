{-# LANGUAGE HexFloatLiterals #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
module Main where

import GHC.Exts

main :: IO ()
main = do
  let d1 :: Double
      d1 = 0x1.fp-3
      d2 :: Double
      d2 = 0x1_0.8_0p+2
      d3 :: Double
      d3 = 0x1.8
      d4 :: Double
      d4 = 0x1p4
      d5 :: Double
      d5 = 0x0.0p0
      r1 :: Rational
      r1 = 0x1.fp-3
      f1 :: Float
      f1 = F# 0x0.1p12#
      d6 :: Double
      d6 = D# 0x0.1p12##
  print (d1, d2, d3, d4, d5)
  print r1
  print (f1, d6)
