{-# LANGUAGE MagicHash, UnboxedTuples #-}
import GHC.Exts

-- Regression test for double2Int#/float2Int# on non-finite and out-of-range
-- values, and decodeFloat / decodeDouble_Int64# / decodeFloat_Int# on
-- +/-Inf, NaN, +/-0.0, and subnormals.
{-# NOINLINE dval #-}
dval :: Double -> Double
dval x = x

{-# NOINLINE fval #-}
fval :: Float -> Float
fval x = x

d2i :: Double -> Int
d2i (D# x) = I# (double2Int# x)

f2i :: Float -> Int
f2i (F# x) = I# (float2Int# x)

decD64 :: Double -> (Int, Int)
decD64 (D# x) = case decodeDouble_Int64# x of (# m, e #) -> (I# (int64ToInt# m), I# e)

main :: IO ()
main = do
  let dZero = dval 0.0
      dNeg0 = dval (-0.0)
      dInf  = dval 1.0 / dZero
      dNInf = dval (-1.0) / dZero
      dNaN  = dZero / dZero
      dSub  = dval 5e-324
      dBig  = dval 1e20
      dNBig = dval (-1e20)
      dLim  = dval 9223372036854775808.0
      dNLim = dval (-9223372036854775808.0)

      fZero = fval 0.0
      fNeg0 = fval (-0.0)
      fInf  = fval 1.0 / fZero
      fNInf = fval (-1.0) / fZero
      fNaN  = fZero / fZero
      fSub  = fval 1.4e-45
      fBig  = fval 1e20
      fNBig = fval (-1e20)
      fLim  = fval 9223372036854775808.0
      fNLim = fval (-9223372036854775808.0)

  print (map d2i [dval 0.0, dval 42.9, dval (-42.9), dNaN, dInf, dNInf, dBig, dNBig, dLim, dNLim])
  print (map f2i [fval 0.0, fval 42.9, fval (-42.9), fNaN, fInf, fNInf, fBig, fNBig, fLim, fNLim])
  print (map decodeFloat [dZero, dNeg0, dval 1.5, dSub, dInf, dNInf, dNaN])
  print (map decD64 [dZero, dNeg0, dval 1.5, dSub, dInf, dNInf, dNaN])
  print (map decodeFloat [fZero, fNeg0, fval 1.5, fSub, fInf, fNInf, fNaN])
