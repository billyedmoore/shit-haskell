{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums, BangPatterns, NoImplicitPrelude #-}
-- A boxed view of the native bignum behind Integer and Natural, and its word access.
module GHC.Num.BigNat
  ( BigNat(..), BigNat#, bigNatIndex#, bigNatSize#, bigNatSize, gcdInt, gcdWord
  , bigNatZero, bigNatOne, bigNatZero#, bigNatOne#, bigNatIsZero, bigNatIsZero#
  , bigNatFromWord#, bigNatFromWord, bigNatToWord#, bigNatToWord
  , bigNatAnd, bigNatOr, bigNatXor, bigNatAdd, bigNatMul, bigNatEq, bigNatEq#, bigNatCompare
  , bigNatNe, bigNatNe#, bigNatLt, bigNatLt#, bigNatLe, bigNatLe#, bigNatGt, bigNatGt#, bigNatGe, bigNatGe#
  -- GHC's API beyond these (cborg, integer-gmp), through the integer primitives
  , WordArray#, bigNatAddWord#, bigNatBit#, bigNatCheck#, bigNatClearBit#, bigNatCompareWord#
  , bigNatComplementBit#, bigNatEqWord#, bigNatGtWord#, bigNatFromAddr#, bigNatFromByteArray#
  , bigNatFromWord2#, bigNatFromWordArray, bigNatFromWordArray#, bigNatGcd, bigNatGcdWord#
  , bigNatMulWord#, bigNatPopCount#, bigNatQuot, bigNatRem, bigNatQuotRem#, bigNatQuotRemWord#
  , bigNatQuotWord#, bigNatRemWord#, bigNatSetBit#, bigNatTestBit#, bigNatShiftL#, bigNatShiftR#
  , bigNatSizeInBase#, bigNatSizeInBase, bigNatSqr, bigNatSub, bigNatSubWord#, bigNatToAddr#
  , bigNatToInt#, bigNatToMutableByteArray#
  , bigNatAddWord, bigNatAndInt#, bigNatAndNot, bigNatAndNotWord#, bigNatAndWord#, bigNatBit
  , bigNatCheck, bigNatCompareWord, bigNatCtz, bigNatCtz#, bigNatCtzWord, bigNatCtzWord#
  , bigNatEncodeDouble#, bigNatFromAbsInt#, bigNatFromAddrBE#, bigNatFromAddrLE#
  , bigNatFromByteArrayBE#, bigNatFromByteArrayLE#, bigNatFromWord64#, bigNatFromWordList
  , bigNatFromWordList#, bigNatFromWordListUnsafe
  , bigNatGtWord, bigNatIndex, bigNatIsOne, bigNatIsOne#, bigNatIsPowerOf2#, bigNatIsTwo
  , bigNatIsTwo#, bigNatLcm, bigNatLcmWord#, bigNatLcmWordWord#
  , bigNatLeWord, bigNatLeWord#, bigNatLog2, bigNatLog2#, bigNatLogBase, bigNatLogBase#
  , bigNatLogBaseWord, bigNatLogBaseWord#, bigNatMulWord, bigNatOrWord#, bigNatPopCount, bigNatPowMod, bigNatPowModWord#, bigNatQuotWord
  , bigNatRemWord, bigNatShiftL, bigNatShiftR, bigNatShiftRNeg#, bigNatSubUnsafe
  , bigNatSubWordUnsafe, bigNatSubWordUnsafe#, bigNatTestBit, bigNatToAddr, bigNatToAddrBE#
  , bigNatToAddrLE#, bigNatToInt, bigNatToMutableByteArrayBE#, bigNatToMutableByteArrayLE#
  , bigNatToWord64#, bigNatToWordList, bigNatToWordMaybe#, bigNatXorWord#, gcdInt#, gcdWord#
  , powModWord#, raiseDivZero_BigNat
  ) where

import GHC.Prim
import GHC.Types
import GHC.Classes
import GHC.Num.Integer
import GHC.Num.Primitives (wordFromAbsInt#, raiseDivZero_Word#, unexpectedValue_Word#)
import GHC.Prim.Exception (raiseDivZero)

data BigNat = BN# { unBigNat :: BigNat# }

instance Eq BigNat where
  BN# a == BN# b = integerEq (integerFromBigNat# a) (integerFromBigNat# b)

instance Ord BigNat where
  compare (BN# a) (BN# b) = integerCompare (integerFromBigNat# a) (integerFromBigNat# b)

-- | The i-th 64-bit word of a bignum (little-endian), 0 beyond its end.
foreign import prim "bigNatIndex" bigNatIndex# :: BigNat# -> Int# -> Word#

-- | The number of 64-bit words of a bignum.
foreign import prim "bigNatSize" bigNatSize# :: BigNat# -> Int#

bigNatSize :: BigNat# -> Word
bigNatSize b = W# (int2Word# (bigNatSize# b))

gcdInt# :: Int# -> Int# -> Int#
gcdInt# a b = integerToInt# (integerGcd (integerFromInt# a) (integerFromInt# b))

gcdInt :: Int -> Int -> Int
gcdInt (I# a) (I# b) = I# (gcdInt# a b)

gcdWord# :: Word# -> Word# -> Word#
gcdWord# a b = integerToWord# (integerGcd (integerFromWord# a) (integerFromWord# b))

gcdWord :: Word -> Word -> Word
gcdWord (W# a) (W# b) = W# (gcdWord# a b)

-- ----- GHC's BigNat API, through the integer primitives (a BigNat# is a magnitude's limbs) -----

bigNatZero :: BigNat
bigNatZero = BN# (integerBigNat# (IS 0#))

bigNatOne :: BigNat
bigNatOne = BN# (integerBigNat# (IS 1#))

bigNatZero# :: (# #) -> BigNat#
bigNatZero# _ = integerBigNat# (IS 0#)

bigNatOne# :: (# #) -> BigNat#
bigNatOne# _ = integerBigNat# (IS 1#)

bigNatIsZero :: BigNat# -> Bool
bigNatIsZero b = isTrue# (bigNatSize# b ==# 0#)

bigNatIsZero# :: BigNat# -> Int#
bigNatIsZero# b = bigNatSize# b ==# 0#

bigNatFromWord# :: Word# -> BigNat#
bigNatFromWord# w = integerBigNat# (integerFromWord# w)

bigNatFromWord :: Word -> BigNat#
bigNatFromWord (W# w) = bigNatFromWord# w

-- | The least significant word.
bigNatToWord# :: BigNat# -> Word#
bigNatToWord# b = bigNatIndex# b 0#

bigNatToWord :: BigNat# -> Word
bigNatToWord b = W# (bigNatToWord# b)

bigNatLift2 :: (Integer -> Integer -> Integer) -> BigNat# -> BigNat# -> BigNat#
bigNatLift2 f a b = integerBigNat# (f (integerFromBigNat# a) (integerFromBigNat# b))

bigNatAnd, bigNatOr, bigNatXor, bigNatAdd, bigNatMul :: BigNat# -> BigNat# -> BigNat#
bigNatAnd = bigNatLift2 integerAnd
bigNatOr = bigNatLift2 integerOr
bigNatXor = bigNatLift2 integerXor
bigNatAdd = bigNatLift2 integerAdd
bigNatMul = bigNatLift2 integerMul

bigNatEq :: BigNat# -> BigNat# -> Bool
bigNatEq a b = integerEq (integerFromBigNat# a) (integerFromBigNat# b)

bigNatEq# :: BigNat# -> BigNat# -> Int#
bigNatEq# a b = if bigNatEq a b then 1# else 0#

bigNatCompare :: BigNat# -> BigNat# -> Ordering
bigNatCompare a b = integerCompare (integerFromBigNat# a) (integerFromBigNat# b)

bigNatNe, bigNatLt, bigNatLe, bigNatGt, bigNatGe :: BigNat# -> BigNat# -> Bool
bigNatNe a b = if bigNatEq a b then False else True
bigNatLt a b = case bigNatCompare a b of { LT -> True; _ -> False }
bigNatLe a b = case bigNatCompare a b of { GT -> False; _ -> True }
bigNatGt a b = case bigNatCompare a b of { GT -> True; _ -> False }
bigNatGe a b = case bigNatCompare a b of { LT -> False; _ -> True }

bigNatNe#, bigNatLt#, bigNatLe#, bigNatGt#, bigNatGe# :: BigNat# -> BigNat# -> Int#
bigNatNe# a b = if bigNatNe a b then 1# else 0#
bigNatLt# a b = if bigNatLt a b then 1# else 0#
bigNatLe# a b = if bigNatLe a b then 1# else 0#
bigNatGt# a b = if bigNatGt a b then 1# else 0#
bigNatGe# a b = if bigNatGe a b then 1# else 0#


-- ----- GHC's API beyond the above (cborg, integer-gmp): each through the integer primitives -----

-- | A bignum's words (GHC.Num.WordArray's name).
type WordArray# = ByteArray#

toI :: BigNat# -> Integer
toI = integerFromBigNat#

fromI :: Integer -> BigNat#
fromI = integerToBigNatClamp

bigNatAddWord# :: BigNat# -> Word# -> BigNat#
bigNatAddWord# a w = fromI (integerAdd (toI a) (integerFromWord# w))

bigNatMulWord# :: BigNat# -> Word# -> BigNat#
bigNatMulWord# a w = fromI (integerMul (toI a) (integerFromWord# w))

bigNatBit# :: Word# -> BigNat#
bigNatBit# i = fromI (integerBit# i)

bigNatCheck# :: BigNat# -> Int#
bigNatCheck# _ = 1#

bigNatTestBit# :: BigNat# -> Word# -> Int#
bigNatTestBit# a n = integerTestBit# (toI a) n

bigNatSetBit# :: BigNat# -> Word# -> BigNat#
bigNatSetBit# a n = fromI (integerOr (toI a) (integerBit# n))

bigNatClearBit# :: BigNat# -> Word# -> BigNat#
bigNatClearBit# a n = case bigNatTestBit# a n of
  0# -> a
  _ -> fromI (integerXor (toI a) (integerBit# n))

bigNatComplementBit# :: BigNat# -> Word# -> BigNat#
bigNatComplementBit# a n = fromI (integerXor (toI a) (integerBit# n))

bigNatCompareWord# :: BigNat# -> Word# -> Ordering
bigNatCompareWord# a w = integerCompare (toI a) (integerFromWord# w)

bigNatEqWord# :: BigNat# -> Word# -> Int#
bigNatEqWord# a w = integerEq# (toI a) (integerFromWord# w)

bigNatGtWord# :: BigNat# -> Word# -> Int#
bigNatGtWord# a w = integerGt# (toI a) (integerFromWord# w)

bigNatFromAddr# :: Word# -> Addr# -> Int# -> State# s -> (# State# s, BigNat# #)
bigNatFromAddr# sz addr e s = case integerFromAddr# sz addr e s of (# s', i #) -> (# s', fromI i #)

bigNatFromByteArray# :: Word# -> ByteArray# -> Word# -> Int# -> State# s -> (# State# s, BigNat# #)
bigNatFromByteArray# sz ba off e s = (# s, fromI (integerFromByteArray sz ba off e) #)

bigNatFromWord2# :: Word# -> Word# -> BigNat#
bigNatFromWord2# h l = fromI (integerAdd (integerShiftL# (integerFromWord# h) 64##) (integerFromWord# l))

-- | The bignum of the first `n` words of an array (least significant first).
bigNatFromWordArray# :: WordArray# -> Word# -> BigNat#
bigNatFromWordArray# wa n = fromI (go (word2Int# n -# 1#) integerZero)
  where
    go i acc = case i <# 0# of
      1# -> acc
      _ -> go (i -# 1#) (integerAdd (integerShiftL# acc 64##) (integerFromWord# (indexWordArray# wa i)))

bigNatFromWordArray :: WordArray# -> Word# -> BigNat
bigNatFromWordArray wa n = BN# (bigNatFromWordArray# wa n)

bigNatGcd :: BigNat# -> BigNat# -> BigNat#
bigNatGcd a b = fromI (integerGcd (toI a) (toI b))

bigNatGcdWord# :: BigNat# -> Word# -> Word#
bigNatGcdWord# a w = integerToWord# (integerGcd (toI a) (integerFromWord# w))

bigNatPopCount# :: BigNat# -> Word#
bigNatPopCount# a = int2Word# (integerPopCount# (toI a))

bigNatQuot :: BigNat# -> BigNat# -> BigNat#
bigNatQuot a b = fromI (integerQuot (toI a) (toI b))

bigNatRem :: BigNat# -> BigNat# -> BigNat#
bigNatRem a b = fromI (integerRem (toI a) (toI b))

bigNatQuotRem# :: BigNat# -> BigNat# -> (# BigNat#, BigNat# #)
bigNatQuotRem# a b = case integerQuotRem# (toI a) (toI b) of (# q, r #) -> (# fromI q, fromI r #)

bigNatQuotWord# :: BigNat# -> Word# -> BigNat#
bigNatQuotWord# a w = fromI (integerQuot (toI a) (integerFromWord# w))

bigNatRemWord# :: BigNat# -> Word# -> Word#
bigNatRemWord# a w = integerToWord# (integerRem (toI a) (integerFromWord# w))

bigNatQuotRemWord# :: BigNat# -> Word# -> (# BigNat#, Word# #)
bigNatQuotRemWord# a w = case integerQuotRem# (toI a) (integerFromWord# w) of (# q, r #) -> (# fromI q, integerToWord# r #)

bigNatShiftL# :: BigNat# -> Word# -> BigNat#
bigNatShiftL# a n = fromI (integerShiftL# (toI a) n)

bigNatShiftR# :: BigNat# -> Word# -> BigNat#
bigNatShiftR# a n = fromI (integerShiftR# (toI a) n)

bigNatSizeInBase# :: Word# -> BigNat# -> Word#
bigNatSizeInBase# b a = case bigNatIsZero# a of
  1# -> 0##
  _ -> integerSizeInBase# b (toI a)

bigNatSizeInBase :: Word -> BigNat# -> Word
bigNatSizeInBase (W# b) a = W# (bigNatSizeInBase# b a)

bigNatSqr :: BigNat# -> BigNat#
bigNatSqr a = fromI (integerSqr (toI a))

-- | `a - b`, or nothing when it would be negative.
bigNatSub :: BigNat# -> BigNat# -> (# (# #) | BigNat# #)
bigNatSub a b = if integerLt (toI a) (toI b) then (# (# #) | #) else (# | fromI (integerSub (toI a) (toI b)) #)

bigNatSubWord# :: BigNat# -> Word# -> (# (# #) | BigNat# #)
bigNatSubWord# a w = bigNatSub a (fromI (integerFromWord# w))

bigNatToAddr# :: BigNat# -> Addr# -> Int# -> State# s -> (# State# s, Word# #)
bigNatToAddr# a = integerToAddr# (toI a)

bigNatToInt# :: BigNat# -> Int#
bigNatToInt# a = integerToInt# (toI a)

bigNatToMutableByteArray# :: BigNat# -> MutableByteArray# s -> Word# -> Int# -> State# s -> (# State# s, Word# #)
bigNatToMutableByteArray# a = integerToMutableByteArray# (toI a)


-- ----- the rest of GHC 9.12's GHC.Num.BigNat exports -----

bigNatAddWord :: BigNat# -> Word -> BigNat#
bigNatAddWord a (W# w) = bigNatAddWord# a w

bigNatMulWord :: BigNat# -> Word -> BigNat#
bigNatMulWord a (W# w) = bigNatMulWord# a w

bigNatQuotWord :: BigNat# -> Word -> BigNat#
bigNatQuotWord a (W# w) = bigNatQuotWord# a w

bigNatRemWord :: BigNat# -> Word -> Word
bigNatRemWord a (W# w) = W# (bigNatRemWord# a w)

-- | Bitwise AND with an Int# (sign-extended, so a negative one keeps the higher limbs).
bigNatAndInt# :: BigNat# -> Int# -> BigNat#
bigNatAndInt# a i = fromI (integerAnd (toI a) (integerFromInt# i))

bigNatAndNot :: BigNat# -> BigNat# -> BigNat#
bigNatAndNot a b = fromI (integerAnd (toI a) (integerComplement (toI b)))

bigNatAndNotWord# :: BigNat# -> Word# -> BigNat#
bigNatAndNotWord# a w = fromI (integerAnd (toI a) (integerComplement (integerFromWord# w)))

bigNatAndWord# :: BigNat# -> Word# -> BigNat#
bigNatAndWord# a w = fromI (integerAnd (toI a) (integerFromWord# w))

bigNatOrWord# :: BigNat# -> Word# -> BigNat#
bigNatOrWord# a w = fromI (integerOr (toI a) (integerFromWord# w))

bigNatXorWord# :: BigNat# -> Word# -> BigNat#
bigNatXorWord# a w = fromI (integerXor (toI a) (integerFromWord# w))

bigNatBit :: Word -> BigNat#
bigNatBit (W# i) = bigNatBit# i

bigNatCheck :: BigNat# -> Bool
bigNatCheck _ = True

bigNatCompareWord :: BigNat# -> Word -> Ordering
bigNatCompareWord a (W# w) = bigNatCompareWord# a w

-- | The number of trailing zero bits (0 for zero).
bigNatCtz# :: BigNat# -> Word#
bigNatCtz# a = case bigNatIsZero# a of
  1# -> 0##
  _ -> go 0# 0##
  where
    go i c = case bigNatIndex# a i of
      0## -> go (i +# 1#) (plusWord# c 64##)
      w -> plusWord# (ctz# w) c

bigNatCtz :: BigNat# -> Word
bigNatCtz a = W# (bigNatCtz# a)

-- | The number of trailing zero words (0 for zero).
bigNatCtzWord# :: BigNat# -> Word#
bigNatCtzWord# a = case bigNatIsZero# a of
  1# -> 0##
  _ -> go 0# 0##
  where
    go i c = case bigNatIndex# a i of
      0## -> go (i +# 1#) (plusWord# c 1##)
      _ -> c

bigNatCtzWord :: BigNat# -> Word
bigNatCtzWord a = W# (bigNatCtzWord# a)

bigNatEncodeDouble# :: BigNat# -> Int# -> Double#
bigNatEncodeDouble# a e = integerEncodeDouble# (toI a) e

bigNatFromAbsInt# :: Int# -> BigNat#
bigNatFromAbsInt# i = bigNatFromWord# (wordFromAbsInt# i)

bigNatFromAddrBE# :: Word# -> Addr# -> State# s -> (# State# s, BigNat# #)
bigNatFromAddrBE# sz addr = bigNatFromAddr# sz addr 1#

bigNatFromAddrLE# :: Word# -> Addr# -> State# s -> (# State# s, BigNat# #)
bigNatFromAddrLE# sz addr = bigNatFromAddr# sz addr 0#

bigNatFromByteArrayBE# :: Word# -> ByteArray# -> Word# -> State# s -> (# State# s, BigNat# #)
bigNatFromByteArrayBE# sz ba off = bigNatFromByteArray# sz ba off 1#

bigNatFromByteArrayLE# :: Word# -> ByteArray# -> Word# -> State# s -> (# State# s, BigNat# #)
bigNatFromByteArrayLE# sz ba off = bigNatFromByteArray# sz ba off 0#

bigNatFromWord64# :: Word64# -> BigNat#
bigNatFromWord64# w = bigNatFromWord# (word64ToWord# w)

bigNatToWord64# :: BigNat# -> Word64#
bigNatToWord64# a = wordToWord64# (bigNatToWord# a)

-- | The bignum of a list of words, most significant first.
bigNatFromWordList :: [Word] -> BigNat#
bigNatFromWordList ws = fromI (go integerZero ws)
  where
    go acc [] = acc
    go acc (W# w : rest) = go (integerOr (integerShiftL# acc 64##) (integerFromWord# w)) rest

bigNatFromWordList# :: [Word] -> WordArray#
bigNatFromWordList# = bigNatFromWordList

bigNatFromWordListUnsafe :: [Word] -> BigNat#
bigNatFromWordListUnsafe = bigNatFromWordList

-- | The words of a bignum, most significant first.
bigNatToWordList :: BigNat# -> [Word]
bigNatToWordList a = go (bigNatSize# a)
  where
    go 0# = []
    go n = W# (bigNatIndex# a (n -# 1#)) : go (n -# 1#)

bigNatToWordMaybe# :: BigNat# -> (# (# #) | Word# #)
bigNatToWordMaybe# a = case bigNatSize# a of
  0# -> (# | 0## #)
  1# -> (# | bigNatIndex# a 0# #)
  _ -> (# (# #) | #)

bigNatIndex :: BigNat# -> Int# -> Word
bigNatIndex a i = W# (bigNatIndex# a i)

bigNatToInt :: BigNat# -> Int
bigNatToInt a = I# (bigNatToInt# a)

bigNatGtWord :: BigNat# -> Word -> Bool
bigNatGtWord a (W# w) = isTrue# (bigNatGtWord# a w)

bigNatLeWord# :: BigNat# -> Word# -> Int#
bigNatLeWord# a w = integerLe# (toI a) (integerFromWord# w)

bigNatLeWord :: BigNat# -> Word -> Bool
bigNatLeWord a (W# w) = isTrue# (bigNatLeWord# a w)

bigNatIsOne# :: BigNat# -> Int#
bigNatIsOne# a = bigNatEqWord# a 1##

bigNatIsOne :: BigNat# -> Bool
bigNatIsOne a = isTrue# (bigNatIsOne# a)

bigNatIsTwo# :: BigNat# -> Int#
bigNatIsTwo# a = bigNatEqWord# a 2##

bigNatIsTwo :: BigNat# -> Bool
bigNatIsTwo a = isTrue# (bigNatIsTwo# a)

bigNatIsPowerOf2# :: BigNat# -> (# (# #) | Word# #)
bigNatIsPowerOf2# a = integerIsPowerOf2# (toI a)

bigNatLcm :: BigNat# -> BigNat# -> BigNat#
bigNatLcm a b = fromI (integerLcm (toI a) (toI b))

bigNatLcmWord# :: BigNat# -> Word# -> BigNat#
bigNatLcmWord# a w = fromI (integerLcm (toI a) (integerFromWord# w))

bigNatLcmWordWord# :: Word# -> Word# -> BigNat#
bigNatLcmWordWord# a b = fromI (integerLcm (integerFromWord# a) (integerFromWord# b))

-- | The floor of the base-2 logarithm (0 for zero).
bigNatLog2# :: BigNat# -> Word#
bigNatLog2# a = case bigNatIsZero# a of
  1# -> 0##
  _ -> integerLog2# (toI a)

bigNatLog2 :: BigNat# -> Word
bigNatLog2 a = W# (bigNatLog2# a)

bigNatLogBase# :: BigNat# -> BigNat# -> Word#
bigNatLogBase# base a = case bigNatLeWord# base 1## of
  1# -> unexpectedValue_Word# (# #)
  _ -> case bigNatEqWord# base 2## of
    1# -> bigNatLog2# a
    _ -> case bigNatIsZero# a of
      1# -> 0##
      _ -> integerLogBase# (toI base) (toI a)

bigNatLogBase :: BigNat# -> BigNat# -> Word
bigNatLogBase base a = W# (bigNatLogBase# base a)

bigNatLogBaseWord# :: Word# -> BigNat# -> Word#
bigNatLogBaseWord# base a = bigNatLogBase# (bigNatFromWord# base) a

bigNatLogBaseWord :: Word -> BigNat# -> Word
bigNatLogBaseWord (W# base) a = W# (bigNatLogBaseWord# base a)

bigNatPopCount :: BigNat# -> Word
bigNatPopCount a = W# (bigNatPopCount# a)

-- | `b ^ e mod m`.
bigNatPowMod :: BigNat# -> BigNat# -> BigNat# -> BigNat#
bigNatPowMod b e m = case bigNatIsZero# m of
  1# -> raiseDivZero_BigNat (# #)
  _ -> fromI (integerPowMod (toI b) (toI e) (toI m))

bigNatPowModWord# :: BigNat# -> BigNat# -> Word# -> Word#
bigNatPowModWord# b e m = case m of
  0## -> raiseDivZero_Word# (# #)
  _ -> integerToWord# (integerPowMod (toI b) (toI e) (integerFromWord# m))

powModWord# :: Word# -> Word# -> Word# -> Word#
powModWord# b e m = case m of
  0## -> raiseDivZero_Word# (# #)
  _ -> integerToWord# (integerPowMod (integerFromWord# b) (integerFromWord# e) (integerFromWord# m))

raiseDivZero_BigNat :: (# #) -> BigNat#
raiseDivZero_BigNat _ = case raiseDivZero of
  !_ -> bigNatZero# (# #)

bigNatShiftL :: BigNat# -> Word -> BigNat#
bigNatShiftL a (W# n) = bigNatShiftL# a n

bigNatShiftR :: BigNat# -> Word -> BigNat#
bigNatShiftR a (W# n) = bigNatShiftR# a n

-- | The magnitude of `(-a) >> n` (an arithmetic shift of the negated number).
bigNatShiftRNeg# :: BigNat# -> Word# -> BigNat#
bigNatShiftRNeg# a n = fromI (integerNegate (integerShiftR# (integerNegate (toI a)) n))

-- | `a - b`, for `a >= b`.
bigNatSubUnsafe :: BigNat# -> BigNat# -> BigNat#
bigNatSubUnsafe a b = fromI (integerSub (toI a) (toI b))

bigNatSubWordUnsafe# :: BigNat# -> Word# -> BigNat#
bigNatSubWordUnsafe# a w = fromI (integerSub (toI a) (integerFromWord# w))

bigNatSubWordUnsafe :: BigNat# -> Word -> BigNat#
bigNatSubWordUnsafe a (W# w) = bigNatSubWordUnsafe# a w

bigNatTestBit :: BigNat# -> Word -> Bool
bigNatTestBit a (W# n) = isTrue# (bigNatTestBit# a n)

bigNatToAddr :: BigNat# -> Addr# -> Int# -> IO Word
bigNatToAddr a addr e = IO (\s -> case bigNatToAddr# a addr e s of (# s', w #) -> (# s', W# w #))

bigNatToAddrBE# :: BigNat# -> Addr# -> State# s -> (# State# s, Word# #)
bigNatToAddrBE# a addr = bigNatToAddr# a addr 1#

bigNatToAddrLE# :: BigNat# -> Addr# -> State# s -> (# State# s, Word# #)
bigNatToAddrLE# a addr = bigNatToAddr# a addr 0#

bigNatToMutableByteArrayBE# :: BigNat# -> MutableByteArray# s -> Word# -> State# s -> (# State# s, Word# #)
bigNatToMutableByteArrayBE# a mba off = bigNatToMutableByteArray# a mba off 1#

bigNatToMutableByteArrayLE# :: BigNat# -> MutableByteArray# s -> Word# -> State# s -> (# State# s, Word# #)
bigNatToMutableByteArrayLE# a mba off = bigNatToMutableByteArray# a mba off 0#
