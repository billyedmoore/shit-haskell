{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts

main :: IO ()
main = do
  -- Int8# wraparound, sign extension, quotRem
  let i8a = intToInt8# 120#
      i8b = intToInt8# 20#
      i8sum = plusInt8# i8a i8b
      i8neg = negateInt8# (intToInt8# 50#)
  print (I# (int8ToInt# i8a), I# (int8ToInt# i8sum), I# (int8ToInt# i8neg))
  case quotRemInt8# (intToInt8# (-100#)) (intToInt8# 7#) of
    (# q, r #) -> print (I# (int8ToInt# q), I# (int8ToInt# r))
  -- Word8# wraparound, zero extension
  let w8a = wordToWord8# 250##
      w8b = wordToWord8# 15##
  print (W# (word8ToWord# (plusWord8# w8a w8b)), W# (word8ToWord# (subWord8# w8b w8a)))
  case quotRemWord8# (wordToWord8# 250##) (wordToWord8# 7##) of
    (# q, r #) -> print (W# (word8ToWord# q), W# (word8ToWord# r))
  -- Int16# / Word16#
  let i16 = plusInt16# (intToInt16# 32760#) (intToInt16# 20#)
      w16 = plusWord16# (wordToWord16# 65530##) (wordToWord16# 10##)
  print (I# (int16ToInt# i16), W# (word16ToWord# w16))
  -- Int32# / Word32#
  let i32 = plusInt32# (intToInt32# 2147483640#) (intToInt32# 10#)
      w32 = subWord32# (wordToWord32# 5##) (wordToWord32# 10##)
  print (I# (int32ToInt# i32), W# (word32ToWord# w32))
  -- Int64# / Word64#
  let i64 = plusInt64# (intToInt64# 1000000000000#) (intToInt64# (-250000000000#))
      w64 = timesWord64# (wordToWord64# 1000000##) (wordToWord64# 1000000##)
  print (I# (int64ToInt# i64), W# (word64ToWord# w64))
  -- Char# primops
  let c1 = 'A'#; c2 = chr# (ord# c1 +# 25#)
  print (C# c1, C# c2, I# (ord# c2), I# (ltChar# c1 c2), I# (eqChar# c2 'Z'#))
