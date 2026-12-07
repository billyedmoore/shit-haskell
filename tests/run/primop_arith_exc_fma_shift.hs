{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Control.Exception (ArithException, catch)
import GHC.Conc (numSparks, par)
import GHC.Exts
import GHC.Prim.Exception (raiseDivZero, raiseOverflow, raiseUnderflow)

main :: IO ()
main = do
  -- 1. ArithException primops
  let showArith :: ArithException -> IO ()
      showArith = print
  catch raiseUnderflow showArith
  catch raiseOverflow showArith
  catch raiseDivZero showArith

  -- 2. Logical right shift on signed Int8# / Int16# / Int32#
  let i8  = I# (int8ToInt#  (uncheckedShiftRLInt8#  (intToInt8#  (-1#)) 1#))
      i8b = I# (int8ToInt#  (uncheckedShiftRLInt8#  (intToInt8#  (-128#)) 7#))
      i16 = I# (int16ToInt# (uncheckedShiftRLInt16# (intToInt16# (-1#)) 1#))
      i32 = I# (int32ToInt# (uncheckedShiftRLInt32# (intToInt32# (-1#)) 1#))
  print (i8, i8b, i16, i32)

  -- 3. FMA Float# and Double# primops
  let f1 = F# (fmaddFloat#  2.0# 3.0# 4.0#)
      f2 = F# (fmsubFloat#  2.0# 3.0# 4.0#)
      f3 = F# (fnmaddFloat# 2.0# 3.0# 4.0#)
      f4 = F# (fnmsubFloat# 2.0# 3.0# 4.0#)
      d1 = D# (fmaddDouble#  2.0## 3.0## 4.0##)
      d2 = D# (fmsubDouble#  2.0## 3.0## 4.0##)
      d3 = D# (fnmaddDouble# 2.0## 3.0## 4.0##)
      d4 = D# (fnmsubDouble# 2.0## 3.0## 4.0##)
  print (f1, f2, f3, f4)
  print (d1, d2, d3, d4)

  -- 4. Subnormal Float vs Double predicates
  print (isDenormalized (1.0e-40 :: Float), isDenormalized (1.0 :: Float))
  print (isDenormalized (1.0e-310 :: Double), isDenormalized (1.0 :: Double))

  -- 5. Spark primops (par# laziness + numSparks)
  let boom :: Int
      boom = error "par must be lazy"
  n <- boom `par` numSparks
  print n
