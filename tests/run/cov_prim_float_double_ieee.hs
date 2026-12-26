{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

main :: IO ()
main = do
  -- Float# & Double# primops
  let f1 = 3.5#; f2 = 2.0#
      d1 = 10.25##; d2 = 4.0##
  print (F# (plusFloat# f1 f2), F# (minusFloat# f1 f2), F# (timesFloat# f1 f2), F# (divideFloat# f1 f2))
  print (F# (negateFloat# f1), F# (sqrtFloat# 9.0#))
  print (D# (d1 +## d2), D# (d1 -## d2), D# (d1 *## d2), D# (d1 /## d2), D# (sqrtDouble# 16.0##))
  print (D# (float2Double# f1), F# (double2Float# d1), I# (double2Int# (-3.9##)), I# (float2Int# 7.8#))
  -- IEEE 754 special values: NaN, +Inf, -Inf, -0.0, subnormals
  let nanD = (0.0 / 0.0) :: Double
      pinf = (1.0 / 0.0) :: Double
      ninf = (-1.0 / 0.0) :: Double
      nz   = (-0.0) :: Double
      pz   = (0.0) :: Double
  print (isNaN nanD, nanD == nanD, nanD /= nanD, nanD < 0, nanD <= 0, nanD > 0)
  print (isInfinite pinf, isInfinite ninf, pinf > ninf, pinf == pinf, pinf + ninf /= pinf + ninf)
  print (isNegativeZero nz, isNegativeZero pz, nz == pz, isInfinite (1.0 / nz), (1.0 / nz) < 0)
  print (encodeFloat 1 (-1074) :: Double, isDenormalized (encodeFloat 1 (-1074) :: Double))
  let (m, e) = decodeFloat (12.5 :: Double)
  print (m, e, encodeFloat m e :: Double)
  print (significand (12.5 :: Double), exponent (12.5 :: Double), scaleFloat 3 (1.5 :: Double))
