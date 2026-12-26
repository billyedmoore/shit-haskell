module Main (main) where

import Numeric (log1p, expm1)

main :: IO ()
main = do
  let pz, nz, pinf, ninf, nanD :: Double
      pz   = 0.0
      nz   = -0.0
      pinf = 1.0 / pz
      ninf = 1.0 / nz
      nanD = 0.0 / 0.0

  print (pz == nz, isNegativeZero pz, isNegativeZero nz)
  print (isInfinite pinf, isInfinite ninf, pinf > 0, ninf < 0)
  print (isNaN nanD, nanD == nanD, nanD /= nanD, nanD < 0, nanD > 0, nanD <= 0, nanD >= 0)
  print (isNaN (nanD + 1.0), isNaN (pinf - pinf), isNaN (0.0 * pinf))
  print (isNegativeZero (atan2 nz 1.0), atan2 pz (-1.0) > 0, atan2 nz (-1.0) < 0)
  print (isIEEE pz, isDenormalized (1e-315 :: Double), isDenormalized (1.0 :: Double))

  -- decodeFloat / encodeFloat / scaleFloat / exponent / significand
  let (m1, e1) = decodeFloat (12.625 :: Double)
      (m2, e2) = decodeFloat (-0.0 :: Double)
      (m3, e3) = decodeFloat (3.5 :: Float)
  print (m1, e1, encodeFloat m1 e1 == (12.625 :: Double))
  print (m2, e2, m3, e3, encodeFloat m3 e3 == (3.5 :: Float))
  print (floatDigits pz, floatRange pz, floatRadix pz)
  print (exponent (8.0 :: Double), significand (8.0 :: Double), scaleFloat 3 (1.25 :: Double))

  -- Rounding modes (banker's rounding: ties to even)
  print (map (round :: Double -> Int) [-3.5, -2.5, -1.5, -0.5, 0.5, 1.5, 2.5, 3.5])
  print (map (truncate :: Double -> Int) [-2.9, -2.1, 2.1, 2.9])
  print (map (floor :: Double -> Int) [-2.9, -2.1, 2.1, 2.9])
  print (map (ceiling :: Double -> Int) [-2.9, -2.1, 2.1, 2.9])
  print (properFraction (-3.75 :: Double) :: (Int, Double))
  print (properFraction (3.75 :: Double) :: (Int, Double))

  -- log1p / expm1 / transcendental exact points
  print (abs (log1p 1e-12 - 1e-12) < 1e-23)
  print (abs (expm1 1e-12 - 1e-12) < 1e-23)
  print (sin 0.0 :: Double, cos 0.0 :: Double, tan 0.0 :: Double)
  print (sinh 0.0 :: Double, cosh 0.0 :: Double, tanh 0.0 :: Double)
  print (asinh 0.0 :: Double, acosh 1.0 :: Double, atanh 0.0 :: Double)
  print (abs (asin 1.0 - pi / 2) < 1e-15, abs (acos (-1.0) - pi) < 1e-15)
