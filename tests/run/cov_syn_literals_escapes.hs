{-# LANGUAGE BinaryLiterals, HexFloatLiterals, NumericUnderscores, MultilineStrings #-}
module Main where

import Data.Char (ord)

multi :: String
multi =
  """
  alpha
    beta
  gamma\nline2
  """

gapped :: String
gapped = "hello \
         \world\&123"

main :: IO ()
main = do
  let b1 = 0b1010_0101 :: Int
      h1 = 0xDEAD_BEEF :: Integer
      o1 = 0o7_5_5 :: Int
      d1 = 1_000_000 :: Int
  print (b1, h1, o1, d1)
  let hf1 = 0x1.8p3 :: Double
      hf2 = 0x1.0p-2 :: Double
      hf3 = 0xA.4p+4 :: Double
      hf4 = 0x1_0.8_0p1 :: Double
  print (hf1, hf2, hf3, hf4)
  let cs = ['\NUL', '\SOH', '\^A', '\DEL', '\65', '\o102', '\x43', '\x03BB']
  print (map ord cs)
  print gapped
  print multi
