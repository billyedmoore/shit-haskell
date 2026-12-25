{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
-- Exercises GHC.Num.WordArray and its interoperability with GHC.Num.BigNat (as used by Agda).
module Main where

import GHC.Exts
import GHC.Num.BigNat
import GHC.Num.Integer (integerFromBigNat#)
import GHC.Num.WordArray

toWords :: WordArray# -> [Word]
toWords wa = [W# (indexWordArray# wa i) | I# i <- [0 .. I# (wordArraySize# wa) - 1]]

-- Verify WordArray# is unambiguous when both GHC.Num.BigNat and GHC.Num.WordArray are imported.
asWordArray :: BigNat# -> WordArray#
asWordArray bn = bn

main :: IO ()
main = do
  -- Basic WordArray# construction & inspection
  let !wa1 = wordArrayFromWord# 0xdeadbeef##
      !wa2 = wordArrayFromWord2# 0x22## 0x11##
  print (I# (wordArraySize# wa1), W# (wordArrayLast# wa1), toWords wa1)
  print (I# (wordArraySize# wa2), W# (wordArrayLast# wa2), toWords wa2)
  print (wordArrayCompareMSWords wa1 wa2, wordArrayCompareMSWords wa2 wa2)

  -- Trimmed mutable construction, fill, read/readOrZero, inplace word add/sub
  let !waTrim = withNewWordArrayTrimmed# 5# \mwa s0 ->
        case mwaFill# mwa 0## 0## 5## s0 of
          s1 -> case mwaWrite# mwa 0# 10## s1 of
            s2 -> case mwaWrite# mwa 1# 20## s2 of
              s3 -> mwaAddInplaceWord# mwa 0# 5## s3
  print (I# (wordArraySize# waTrim), toWords waTrim)

  -- withNewWordArrayTrimmedMaybe# (both Nothing and Just branches)
  let !resFail = withNewWordArrayTrimmedMaybe# 2# \mwa s0 ->
        case mwaWrite# mwa 0# 1## s0 of
          s1 -> case mwaWrite# mwa 1# 0## s1 of
            s2 -> mwaSubInplaceWord# mwa 0# 2## s2
      !resOk = withNewWordArrayTrimmedMaybe# 2# \mwa s0 ->
        case mwaWrite# mwa 0# 1## s0 of
          s1 -> case mwaWrite# mwa 1# 1## s1 of
            s2 -> mwaSubInplaceWord# mwa 0# 2## s2
  case resFail of
    (# (# #) | #) -> putStrLn "underflow"
    (# | wa #) -> print (toWords wa)
  case resOk of
    (# (# #) | #) -> putStrLn "unexpected underflow"
    (# | wa #) -> print (I# (wordArraySize# wa), toWords wa)

  -- mwaInitArrayPlusWord, mwaInitArrayBinOp, mwaAddInplaceArray, mwaSubInplaceArray
  let !waMax = wordArrayFromWord2# maxBoundWord# maxBoundWord#
      !waPlus1 = withNewWordArray# 3# \mwa s -> mwaInitArrayPlusWord mwa waMax 1## s
      !waXor = withNewWordArrayTrimmed# 2# \mwa s -> mwaInitArrayBinOp mwa wa2 wa2 xor# s
  print (I# (wordArraySize# waPlus1), toWords waPlus1)
  print (I# (wordArraySize# waXor), toWords waXor)

  -- Interop with BigNat# (Agda.Utils.VarSet style: wordArraySize# / indexWordArray# on BigNat#)
  let !bn0 = bigNatFromWord# 0x5##
      !bn1 = bigNatSetBit# (bigNatOrWord# bn0 0x10##) 70##
      !bn2 = bigNatOr bn1 (bigNatBit# 130##)
      !bn3 = bigNatClearBit# bn2 70##
      !waBn = asWordArray bn2
  print
    ( I# (bigNatSize# bn2)
    , I# (wordArraySize# waBn)
    , toWords waBn
    , W# (wordArrayLast# waBn)
    )
  print
    ( W# (bigNatPopCount# bn2)
    , I# (bigNatTestBit# bn2 70##)
    , I# (bigNatTestBit# bn3 70##)
    , I# (bigNatTestBit# bn3 130##)
    )
  print
    ( bigNatEq bn2 bn2
    , bigNatEq bn2 bn3
    , bigNatCompare bn2 bn3
    , integerFromBigNat# bn3
    )
  where
    maxBoundWord# :: Word#
    maxBoundWord# = case (maxBound :: Word) of W# w -> w
