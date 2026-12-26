module Main where

import Data.Bits
import Data.Char
import Data.Complex
import Data.Fixed
import Data.Ratio
import Data.Word (Word16)
import Numeric
import Text.Printf
import Text.Read (readEither, readMaybe)

-- Covers Data.Fixed, Data.Complex, Data.Ratio, Numeric, Text.Printf,
-- Text.Read, Data.Char Unicode categories, and Data.Bits.

main :: IO ()
main = do
  -- Data.Fixed
  let f2 = 12.34 :: Centi
      f6 = 1.000500 :: Micro
      f12 = 3.141592653589 :: Pico
  print (f2 + 0.66, div' f2 5 :: Int, mod' f2 5, divMod' (7.5 :: Deci) 2 :: (Int, Deci))
  print (showFixed True f6, showFixed False f6, f12 > 3)

  -- Data.Complex
  let z1 = 3.0 :+ 4.0 :: Complex Double
      z2 = 1.0 :+ (-2.0) :: Complex Double
  print (z1 + z2, z1 * z2, conjugate z1, round (magnitude z1) :: Int)
  let z3 = mkPolar 5.0 0.0
  print (round (realPart z3) :: Int, round (imagPart z3) :: Int)

  -- Data.Ratio
  let r1 = (6 % 9) :: Rational
      r2 = (5 % 6) :: Rational
  print (r1, numerator r1, denominator r1, r1 + r2, r1 * r2, approxRational (3.14159 :: Double) 0.001)

  -- Numeric formatting & parsing
  putStrLn (showHex (255 :: Int) "" ++ "|" ++ showOct (64 :: Int) "" ++ "|" ++ showBin (42 :: Int) "")
  putStrLn (showFFloat (Just 3) (12.3456 :: Double) "" ++ "|" ++ showEFloat (Just 2) (1234.5 :: Double) "")
  print (readHex "ff" :: [(Int, String)], readOct "77" :: [(Int, String)], readSigned readDec "-42" :: [(Int, String)])

  -- Text.Printf & Text.Read
  putStrLn (printf "%05d %-6s 0x%x %.2f" (42 :: Int) "hi" (255 :: Int) (3.14159 :: Double))
  print (readMaybe "12345" :: Maybe Int, readMaybe "nope" :: Maybe Int)
  print (readEither "(True, 7)" :: Either String (Bool, Int))

  -- Data.Char Unicode categories & case
  print (generalCategory 'A', generalCategory 'a', generalCategory '7', generalCategory 'λ', generalCategory ' ')
  print (toUpper 'ß', toLower 'Ω', toTitle 'a', digitToInt 'F', intToDigit 14)

  -- Data.Bits
  let w = 0x1234 :: Word16
  print (popCount w, countLeadingZeros w, countTrailingZeros w, rotateL w 4, rotateR w 4)
  print (setBit (0 :: Word16) 5, clearBit 0xFF (0 :: Int) :: Word16, complementBit (0 :: Word16) 3)
