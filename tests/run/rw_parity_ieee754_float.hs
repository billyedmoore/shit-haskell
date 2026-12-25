module Main where

import Data.Ratio (Ratio, approxRational, denominator, numerator, (%))
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import Numeric (showHex)

{-# NOINLINE hideD #-}
hideD :: Double -> Double
hideD x = x

{-# NOINLINE hideF #-}
hideF :: Float -> Float
hideF x = x

hex32 :: Float -> String
hex32 f = showHex (castFloatToWord32 f) ""

hex64 :: Double -> String
hex64 d = showHex (castDoubleToWord64 d) ""

main :: IO ()
main = do
  let pzD = hideD 0.0
      nzD = hideD (-0.0)
      infD = hideD 1.0 / pzD
      ninfD = hideD (-1.0) / pzD
      nanD = pzD / pzD

      pzF = hideF 0.0
      nzF = hideF (-0.0)
      infF = hideF 1.0 / pzF
      ninfF = hideF (-1.0) / pzF
      nanF = pzF / pzF

  -- -0.0, NaN, Infinity behavior
  print (isNegativeZero pzD, isNegativeZero nzD, pzD == nzD, isInfinite (1 / nzD), (1 / nzD) < 0)
  print (isNegativeZero pzF, isNegativeZero nzF, pzF == nzF, isInfinite (1 / nzF), (1 / nzF) < 0)
  print (isNaN nanD, nanD == nanD, nanD /= nanD, nanD < 0, nanD > 0)
  print (isNaN nanF, nanF == nanF, nanF /= nanF, isInfinite infD, isInfinite ninfD, isInfinite infF, isInfinite ninfF)
  print (atan2 nzD (-1.0) < 0, atan2 pzD (-1.0) > 0)

  -- IEEE-754 exact bit casts
  let fVals = [pzF, nzF, hideF 1.0, hideF (-2.5), infF, ninfF, hideF 1.4e-45]
      dVals = [pzD, nzD, hideD 1.0, hideD (-2.5), infD, ninfD, hideD 5e-324]
  print (map hex32 fVals)
  print (map hex64 dVals)
  print (map (\f -> castWord32ToFloat (castFloatToWord32 f) == f) fVals)
  print (map (\d -> castWord64ToDouble (castDoubleToWord64 d) == d) dVals)

  -- encodeFloat / decodeFloat round-trip
  let rtD x = let (m, e) = decodeFloat x in encodeFloat m e == (x :: Double)
      rtF x = let (m, e) = decodeFloat x in encodeFloat m e == (x :: Float)
  print (map rtD [hideD 0.0, hideD 1.5, hideD (-123.75), hideD 5e-324])
  print (map rtF [hideF 0.0, hideF 1.5, hideF (-123.75), hideF 1.4e-45])

  -- Data.Ratio exact arithmetic
  let harmonic = sum [1 % n | n <- [1 .. 12 :: Integer]] :: Ratio Integer
      prod = (3 % 7) * ((-14) % 9) + (5 % 6)
  print (numerator harmonic, denominator harmonic, harmonic)
  print (numerator prod, denominator prod, prod)
  print (approxRational (3.141592653589793 :: Double) 1e-4)
