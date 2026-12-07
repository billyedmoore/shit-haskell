{-# LANGUAGE MagicHash #-}
import GHC.Exts

-- Regression test for Float# single-precision unary/binary primops.
-- Previously machine/prims_num.rs computed unary Float# ops in f64 without
-- rounding to f32, causing `sqrt (2.0 :: Float) == 1.4142135` to return False.
{-# NOINLINE fval #-}
fval :: Float -> Float
fval x = x

bitsF :: Float -> Word
bitsF (F# x) = W# (word32ToWord# (castFloatToWord32# x))

main :: IO ()
main = do
  let x = fval 2.0
      y = fval 0.5
      z = fval 1.5
  print (sqrt x == (1.4142135 :: Float))
  print (bitsF (sqrt x), sqrt x == sqrt (fval 2.0))
  print (bitsF (sin x), sin x == sin (fval 2.0))
  print (bitsF (cos x), cos x == cos (fval 2.0))
  print (bitsF (tan y), tan y == tan (fval 0.5))
  print (bitsF (exp y), exp y == exp (fval 0.5))
  print (bitsF (log x), log x == log (fval 2.0))
  print (bitsF (asin y), bitsF (acos y), bitsF (atan y))
  print (bitsF (sinh y), bitsF (cosh y), bitsF (tanh y))
  print (bitsF (asinh y), bitsF (acosh z), bitsF (atanh y))
  print (bitsF (x ** y), (x ** y) == sqrt x)
  print (bitsF (x + fval 1e-7), (x + fval 1e-7) == x)
