-- The rest of ghc-bignum's API: BigNat (mod, arithmoi: bigNatSubWordUnsafe#), Natural
-- (binary: naturalFromAddr) and GHC.Num.Primitives.
{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
import GHC.Num.BigNat
import GHC.Num.Integer
import GHC.Num.Natural
import GHC.Num.Primitives
import GHC.Exts
import GHC.IO (IO(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))
import Foreign.Storable (pokeByteOff)
import GHC.Word (Word8, Word64(..))

big :: Integer
big = 2 ^ (130 :: Int) + 2 ^ (64 :: Int) * 3 + 40

i :: BigNat# -> Integer
i = integerFromBigNat#

mb :: (# (# #) | Word# #) -> Maybe Word
mb (# | w #) = Just (W# w)
mb (# _ | #) = Nothing

main :: IO ()
main = do
  case big of
    IP b -> run b
    _ -> putStrLn "small"
  prims
  nat

run :: BigNat# -> IO ()
run b = do
  print (i (bigNatSubWordUnsafe# b 40##), i (bigNatSubWordUnsafe b 41), i (bigNatSubUnsafe b (bigNatFromWord# 7##)))
  print (i (bigNatAddWord b 1), i (bigNatMulWord b 2), i (bigNatQuotWord b 3), bigNatRemWord b 1000)
  print (i (bigNatAndInt# b (-2#)), i (bigNatAndInt# b 255#), i (bigNatAndNot b (bigNatFromWord# 8##)))
  print (i (bigNatAndWord# b 0xff##), i (bigNatOrWord# b 1##), i (bigNatXorWord# b 0xf##), i (bigNatAndNotWord# b 8##))
  print (bigNatCtz b, bigNatCtzWord b, bigNatCtz (bigNatShiftL b 200), bigNatCtzWord (bigNatShiftL b 200))
  print (D# (bigNatEncodeDouble# b 2#), i (bigNatFromAbsInt# (-17#)), bigNatCheck b, bigNatCompareWord b 3)
  print (bigNatToWordList b, i (bigNatFromWordList [1, 2, 3]), i (bigNatFromWordList [0, 0, 5]))
  print (bigNatIndex b 1#, bigNatIndex b 2#, bigNatSize b, bigNatToInt (bigNatFromWord# 99##))
  print (bigNatLt b b, bigNatLe b b, bigNatGt b (bigNatFromWord# 1##), bigNatGe b b, bigNatNe b b)
  print (I# (bigNatLt# b b), I# (bigNatGe# b b), bigNatGtWord b 9, bigNatLeWord b 9, I# (bigNatLeWord# b 9##))
  print (bigNatIsOne (bigNatFromWord# 1##), bigNatIsTwo (bigNatFromWord# 2##), bigNatIsOne b)
  print (mb (bigNatIsPowerOf2# b), mb (bigNatIsPowerOf2# (bigNatShiftL (bigNatFromWord# 1##) 99)))
  print (mb (bigNatToWordMaybe# b), mb (bigNatToWordMaybe# (bigNatFromWord# 5##)))
  print (i (bigNatLcm b (bigNatFromWord# 6##)), i (bigNatLcmWord# b 9##), i (bigNatLcmWordWord# 12## 18##))
  print (bigNatLog2 b, bigNatLogBase (bigNatFromWord# 10##) b, bigNatLogBaseWord 3 b, bigNatPopCount b)
  print (i (bigNatPowMod b (bigNatFromWord# 5##) (bigNatFromWord# 1000003##)), W# (bigNatPowModWord# b (bigNatFromWord# 3##) 97##))
  print (W# (powModWord# 3## 200## 1000##), I# (gcdInt# 12# 18#), gcdInt 12 18, W# (gcdWord# 12## 30##), gcdWord 7 21)
  print (i (bigNatShiftRNeg# b 3##), i (bigNatShiftRNeg# (bigNatFromWord# 7##) 1##), i (bigNatShiftR b 64))
  print (bigNatTestBit b 130, bigNatTestBit b 129, i (bigNatBit 70), W64# (bigNatToWord64# b), i (bigNatFromWord64# (wordToWord64# 77##)))
  allocaBytes 32 $ \(Ptr a) -> do
    n <- bigNatToAddr b a 1#
    m <- IO (\s -> case bigNatFromAddrBE# (case n of W# w -> w) a s of (# s', r #) -> (# s', i r #))
    n2 <- IO (\s -> case bigNatToAddrLE# b a s of (# s', w #) -> (# s', W# w #))
    m2 <- IO (\s -> case bigNatFromAddrLE# (case n2 of W# w -> w) a s of (# s', r #) -> (# s', i r #))
    print (n, m, n2, m2)

prims :: IO ()
prims = do
  print (I# (absI# (-5#)), I# (sgnI# (-5#)), I# (cmpI# 3# 4#), W# (popCntI# 7#), cmpW# 3## 2##)
  print (W# (andNot# 0xff## 0x0f##), W# (bitW# 5#), W# (maxW# 3## 9##), W# (minW# 3## 9##), I# (maxI# 3# 9#), I# (minI# 3# 9#))
  print (I# (testBitI# 5# 2##), I# (testBitW# 5## 1##), W# (shiftRW# 256## 4##), W# (shiftRW# 256## 64##))
  print (W# (wordLog2# 1000##), W# (wordLogBase# 10## 1000##), W# (wordSizeInBase# 16## 255##), mb (wordIsPowerOf2# 64##))
  print (W# (wordReverseBytes# 0x0102030405060708##), W# (wordReverseBits# 1##), W# (wordReverseBits32# 1##))
  print (D# (intEncodeDouble# (-3#) 4#), D# (wordEncodeDouble# 3## (-1#)), W# (wordFromAbsInt# (-9#)), I# (notB# 1#), I# (1# &&# 0#), I# (1# ||# 0#))
  case plusWord3# 0xffffffffffffffff## 2## 3## of (# h, l #) -> print (W# h, W# l)
  case quotRemWord3# (# 1##, 0## #) 3## of (# (# q1, q0 #), r #) -> print (W# q1, W# q0, W# r)
  allocaBytes 16 $ \(Ptr a) -> do
    mapM_ (\k -> pokeByteOff (Ptr a) k (fromIntegral (k + 1) :: Word8)) [0 .. 15]
    w1 <- IO (\s -> case wordFromAddr# 3## a 1# s of (# s', w #) -> (# s', W# w #))
    w2 <- IO (\s -> case wordFromAddrLE# 3## a s of (# s', w #) -> (# s', W# w #))
    w3 <- IO (\s -> case wordFromAddrBE# 8## a s of (# s', w #) -> (# s', W# w #))
    n <- IO (\s -> case wordToAddrBE# 0x0a0b0c## a s of (# s', w #) -> (# s', W# w #))
    w4 <- IO (\s -> case wordFromAddrBE# 3## a s of (# s', w #) -> (# s', W# w #))
    print (w1, w2, w3, n, w4)

nat :: IO ()
nat = allocaBytes 32 $ \(Ptr a) -> do
  let n = 2 ^ (70 :: Int) + 513 :: Natural
  c <- naturalToAddr n a 1#
  r <- naturalFromAddr (case c of W# w -> w) a 1#
  c2 <- IO (\s -> case naturalToAddr# n a 0# s of (# s', w #) -> (# s', W# w #))
  r2 <- IO (\s -> naturalFromAddr# (case c2 of W# w -> w) a 0# s)
  print (c, r, c2, r2)
