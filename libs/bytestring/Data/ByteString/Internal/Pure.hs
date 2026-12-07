-- Enable yields to make `isValidUtf8` safe to use on large inputs.
{-# OPTIONS_GHC -fno-omit-yields #-}

-- | Haskell implementation of C bits
module Data.ByteString.Internal.Pure
  ( -- * standard string.h functions
    strlen
  , memchr
  , memcmp
    -- * fpstring.c
  , intersperse
  , countOcc
  , countOccBA
  , reverseBytes
  , findMaximum
  , findMinimum
  , quickSort
  , elemIndex
  , isValidUtf8
  , isValidUtf8BA
  -- * itoa.c
  , encodeSignedDec
  , encodeUnsignedDec
  , encodeUnsignedDecPadded
  , encodeUnsignedHex
  , encodeSignedDecInt#
  , encodeUnsignedDecWord#
  , encodeUnsignedDecPaddedWord#
  , encodeUnsignedHexWord#
  -- * static tables (unaligned!)
  , lower_hex_table
  , digit_pairs_table
  )
where

import Prelude

import GHC.Exts
import GHC.IO                   (IO(..))
import GHC.Types                (Int (..))
import GHC.Word                 (Word8(..), Word(..))
import GHC.Int                  (Int8(..))

import Data.Bits                (Bits(..), shiftR, (.&.))
import Data.Word
import Foreign.Ptr              (plusPtr, nullPtr)
import Foreign.Storable         (Storable(..))
import Control.Monad            (when)
import Control.Exception        (assert)

import Data.ByteString.Utils.ByteOrder
import Data.ByteString.Utils.UnalignedAccess

----------------------------------------------------------------
-- Haskell versions of standard functions in string.h
----------------------------------------------------------------

strlen :: Ptr Word8 -> IO Int
strlen (Ptr base#) = IO $ \s0 ->
  let go i#
        | isTrue# (word8ToWord# (indexWord8OffAddr# base# i#) `eqWord#` 0##) = i#
        | isTrue# (next# >=# 0#) = go next#
        | otherwise = errorWithoutStackTrace
            "bytestring: strlen: String length does not fit in a Haskell Int"
        where next# = i# +# 1#
  in case go 0# of r# -> (# s0, I# r# #)

memchr :: Ptr Word8 -> Word8 -> Int -> IO (Ptr Word8)
memchr (Ptr base#) (W8# target#) (I# len#) = IO $ \s0 ->
  let t# = word8ToWord# target#
      go i#
        | isTrue# (i# >=# len#) = nullAddr#
        | isTrue# (word8ToWord# (indexWord8OffAddr# base# i#) `eqWord#` t#) = plusAddr# base# i#
        | otherwise = go (i# +# 1#)
  in case go 0# of r# -> (# s0, Ptr r# #)

memcmp :: Ptr Word8 -> Ptr Word8 -> Int -> IO Int
memcmp (Ptr p1#) (Ptr p2#) (I# len#) = IO $ \s0 ->
  let go i#
        | isTrue# (i# >=# len#) = 0#
        | isTrue# (b1# `eqWord#` b2#) = go (i# +# 1#)
        | isTrue# (b1# `ltWord#` b2#) = -1#
        | otherwise = 1#
        where
          b1# = word8ToWord# (indexWord8OffAddr# p1# i#)
          b2# = word8ToWord# (indexWord8OffAddr# p2# i#)
  in case go 0# of r# -> (# s0, I# r# #)

----------------------------------------------------------------
-- Haskell versions of functions in fpstring.c
----------------------------------------------------------------

-- | duplicate a string, interspersing the character through the elements of the
-- duplicated string
intersperse :: Ptr Word8 -> Ptr Word8 -> Int -> Word8 -> IO ()
intersperse (Ptr dst#) (Ptr src#) (I# len#) (W8# w#) = IO $ \s0 ->
  if isTrue# (len# <=# 0#)
    then (# s0, () #)
    else
      let last# = len# -# 1#
          go si# di# s
            | isTrue# (si# ==# last#) =
                case readWord8OffAddr# src# si# s of
                  (# s1, c# #) -> case writeWord8OffAddr# dst# di# c# s1 of
                    s2 -> (# s2, () #)
            | otherwise =
                case readWord8OffAddr# src# si# s of
                  (# s1, c# #) -> case writeWord8OffAddr# dst# di# c# s1 of
                    s2 -> case writeWord8OffAddr# dst# (di# +# 1#) w# s2 of
                      s3 -> go (si# +# 1#) (di# +# 2#) s3
      in go 0# 0# s0

countOccBA :: ByteArray# -> Int -> Word8 -> IO Int
countOccBA ba# (I# len#) (W8# w#) = IO $ \s0 ->
  let t# = word8ToWord# w#
      go n# i#
        | isTrue# (i# >=# len#) = n#
        | isTrue# (word8ToWord# (indexWord8Array# ba# i#) `eqWord#` t#) = go (n# +# 1#) (i# +# 1#)
        | otherwise = go n# (i# +# 1#)
  in case go 0# 0# of r# -> (# s0, I# r# #)

countOcc :: Ptr Word8 -> Int -> Word8 -> IO Int
countOcc (Ptr p#) (I# len#) (W8# w#) = IO $ \s0 ->
  let t# = word8ToWord# w#
      go n# i#
        | isTrue# (i# >=# len#) = n#
        | isTrue# (word8ToWord# (indexWord8OffAddr# p# i#) `eqWord#` t#) = go (n# +# 1#) (i# +# 1#)
        | otherwise = go n# (i# +# 1#)
  in case go 0# 0# of r# -> (# s0, I# r# #)

-- | Haskell equivalent of C `sbs_elem_index`
elemIndex :: ByteArray# -> Word8 -> Int -> IO Int
elemIndex ba# (W8# w#) (I# len#) = IO $ \s0 ->
  let t# = word8ToWord# w#
      go i#
        | isTrue# (i# >=# len#) = -1#
        | isTrue# (word8ToWord# (indexWord8Array# ba# i#) `eqWord#` t#) = i#
        | otherwise = go (i# +# 1#)
  in case go 0# of r# -> (# s0, I# r# #)

-- | Reverse n-bytes from the second pointer into the first
reverseBytes :: Ptr Word8 -> Ptr Word8 -> Int -> IO ()
reverseBytes (Ptr dst#) (Ptr src#) (I# n#) = IO $ \s0 ->
  let go si# di# s
        | isTrue# (di# <# 0#) = (# s, () #)
        | otherwise =
            case readWord8OffAddr# src# si# s of
              (# s1, c# #) -> case writeWord8OffAddr# dst# di# c# s1 of
                s2 -> go (si# +# 1#) (di# -# 1#) s2
  in go 0# (n# -# 1#) s0

findMaximum :: Ptr Word8 -> Int -> IO Word8
findMaximum (Ptr p#) (I# n#) = assert (I# n# > 0) $ IO $ \s0 ->
  let go m# i#
        | isTrue# (i# >=# n#) = m#
        | isTrue# (c# `gtWord#` m#) = go c# (i# +# 1#)
        | otherwise = go m# (i# +# 1#)
        where c# = word8ToWord# (indexWord8OffAddr# p# i#)
  in case go (word8ToWord# (indexWord8OffAddr# p# 0#)) 1# of
       r# -> (# s0, W8# (wordToWord8# r#) #)

findMinimum :: Ptr Word8 -> Int -> IO Word8
findMinimum (Ptr p#) (I# n#) = assert (I# n# > 0) $ IO $ \s0 ->
  let go m# i#
        | isTrue# (i# >=# n#) = m#
        | isTrue# (c# `ltWord#` m#) = go c# (i# +# 1#)
        | otherwise = go m# (i# +# 1#)
        where c# = word8ToWord# (indexWord8OffAddr# p# i#)
  in case go (word8ToWord# (indexWord8OffAddr# p# 0#)) 1# of
       r# -> (# s0, W8# (wordToWord8# r#) #)

quickSort :: Ptr Word8 -> Int -> IO ()
quickSort !p !n
  | n <= 0    = pure ()
  | otherwise = quick_sort p 0 (n - 1)

quick_sort :: Ptr Word8 -> Int -> Int -> IO ()
quick_sort !p !low !high
  | low >= high = pure ()
  | otherwise   = do
    pivot_index <- partition p low high
    quick_sort p low (pivot_index-1)
    quick_sort p (pivot_index+1) high

partition :: Ptr Word8 -> Int -> Int -> IO Int
partition !p !low !high = do
  pivot <- peekByteOff p high :: IO Word8
  let go !i !j
        | j > high  = pure (i-1)
        | otherwise = do
          jv <- peekByteOff p j
          if (jv <= pivot)
            then do
              when (i /= j) $ do
                iv <- peekByteOff p i :: IO Word8
                pokeByteOff p j iv
                pokeByteOff p i jv
              go (i+1) (j+1)
            else
              go i (j+1)
  go low low

isCont# :: Word# -> Int#
isCont# b# = (b# `and#` 0xC0##) `eqWord#` 0x80##
{-# INLINE isCont# #-}

isValidUtf8BA :: ByteArray# -> Int -> IO Bool
isValidUtf8BA ba# (I# len#) = IO $ \s0 ->
  let go i#
        | isTrue# (i# >=# len#) = True
        | isTrue# (b0# `ltWord#` 0x80##) = go (i# +# 1#)
        | isTrue# (b0# `geWord#` 0xC2##) && isTrue# (b0# `leWord#` 0xDF##) =
            if isTrue# (i# +# 1# <# len#) && isTrue# (isCont# (word8ToWord# (indexWord8Array# ba# (i# +# 1#))))
              then go (i# +# 2#)
              else False
        | isTrue# (b0# `geWord#` 0xE0##) && isTrue# (b0# `leWord#` 0xEF##) =
            if isTrue# (i# +# 2# <# len#)
              then let b1# = word8ToWord# (indexWord8Array# ba# (i# +# 1#))
                       b2# = word8ToWord# (indexWord8Array# ba# (i# +# 2#))
                   in if isTrue# (isCont# b1#) && isTrue# (isCont# b2#) &&
                         ( (isTrue# (b0# `eqWord#` 0xE0##) && isTrue# (b1# `geWord#` 0xA0##))
                        || (isTrue# (b0# `geWord#` 0xE1##) && isTrue# (b0# `leWord#` 0xEC##))
                        || (isTrue# (b0# `eqWord#` 0xED##) && isTrue# (b1# `leWord#` 0x9F##))
                        || (isTrue# (b0# `geWord#` 0xEE##)) )
                        then go (i# +# 3#)
                        else False
              else False
        | isTrue# (b0# `geWord#` 0xF0##) && isTrue# (b0# `leWord#` 0xF4##) =
            if isTrue# (i# +# 3# <# len#)
              then let b1# = word8ToWord# (indexWord8Array# ba# (i# +# 1#))
                       b2# = word8ToWord# (indexWord8Array# ba# (i# +# 2#))
                       b3# = word8ToWord# (indexWord8Array# ba# (i# +# 3#))
                   in if isTrue# (isCont# b1#) && isTrue# (isCont# b2#) && isTrue# (isCont# b3#) &&
                         ( (isTrue# (b0# `eqWord#` 0xF0##) && isTrue# (b1# `geWord#` 0x90##))
                        || (isTrue# (b0# `geWord#` 0xF1##) && isTrue# (b0# `leWord#` 0xF3##))
                        || (isTrue# (b0# `eqWord#` 0xF4##) && isTrue# (b1# `leWord#` 0x8F##)) )
                        then go (i# +# 4#)
                        else False
              else False
        | otherwise = False
        where b0# = word8ToWord# (indexWord8Array# ba# i#)
  in case go 0# of !r -> (# s0, r #)

isValidUtf8 :: Ptr Word8 -> Int -> IO Bool
isValidUtf8 (Ptr p#) (I# len#) = IO $ \s0 ->
  let go i#
        | isTrue# (i# >=# len#) = True
        | isTrue# (b0# `ltWord#` 0x80##) = go (i# +# 1#)
        | isTrue# (b0# `geWord#` 0xC2##) && isTrue# (b0# `leWord#` 0xDF##) =
            if isTrue# (i# +# 1# <# len#) && isTrue# (isCont# (word8ToWord# (indexWord8OffAddr# p# (i# +# 1#))))
              then go (i# +# 2#)
              else False
        | isTrue# (b0# `geWord#` 0xE0##) && isTrue# (b0# `leWord#` 0xEF##) =
            if isTrue# (i# +# 2# <# len#)
              then let b1# = word8ToWord# (indexWord8OffAddr# p# (i# +# 1#))
                       b2# = word8ToWord# (indexWord8OffAddr# p# (i# +# 2#))
                   in if isTrue# (isCont# b1#) && isTrue# (isCont# b2#) &&
                         ( (isTrue# (b0# `eqWord#` 0xE0##) && isTrue# (b1# `geWord#` 0xA0##))
                        || (isTrue# (b0# `geWord#` 0xE1##) && isTrue# (b0# `leWord#` 0xEC##))
                        || (isTrue# (b0# `eqWord#` 0xED##) && isTrue# (b1# `leWord#` 0x9F##))
                        || (isTrue# (b0# `geWord#` 0xEE##)) )
                        then go (i# +# 3#)
                        else False
              else False
        | isTrue# (b0# `geWord#` 0xF0##) && isTrue# (b0# `leWord#` 0xF4##) =
            if isTrue# (i# +# 3# <# len#)
              then let b1# = word8ToWord# (indexWord8OffAddr# p# (i# +# 1#))
                       b2# = word8ToWord# (indexWord8OffAddr# p# (i# +# 2#))
                       b3# = word8ToWord# (indexWord8OffAddr# p# (i# +# 3#))
                   in if isTrue# (isCont# b1#) && isTrue# (isCont# b2#) && isTrue# (isCont# b3#) &&
                         ( (isTrue# (b0# `eqWord#` 0xF0##) && isTrue# (b1# `geWord#` 0x90##))
                        || (isTrue# (b0# `geWord#` 0xF1##) && isTrue# (b0# `leWord#` 0xF3##))
                        || (isTrue# (b0# `eqWord#` 0xF4##) && isTrue# (b1# `leWord#` 0x8F##)) )
                        then go (i# +# 4#)
                        else False
              else False
        | otherwise = False
        where b0# = word8ToWord# (indexWord8OffAddr# p# i#)
  in case go 0# of !r -> (# s0, r #)

----------------------------------------------------------------
-- Haskell versions of functions in itoa.c
----------------------------------------------------------------

reverseRange# :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
reverseRange# base# lo# hi# s
  | isTrue# (lo# <# hi#) =
      case readWord8OffAddr# base# lo# s of
        (# s1, c1# #) -> case readWord8OffAddr# base# hi# s1 of
          (# s2, c2# #) -> case writeWord8OffAddr# base# lo# c2# s2 of
            s3 -> case writeWord8OffAddr# base# hi# c1# s3 of
              s4 -> reverseRange# base# (lo# +# 1#) (hi# -# 1#) s4
  | otherwise = s

encodeUnsignedDecWord# :: Word# -> Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
encodeUnsignedDecWord# v# base# off# s0
  | isTrue# (v# `ltWord#` 10##) =
      case writeWord8OffAddr# base# off# (wordToWord8# (plusWord# 48## v#)) s0 of
        s1 -> (# s1, off# +# 1# #)
  | isTrue# (v# `ltWord#` 100##) =
      let q# = v# `quotWord#` 10##
          r# = v# `minusWord#` (q# `timesWord#` 10##)
      in case writeWord8OffAddr# base# off# (wordToWord8# (plusWord# 48## q#)) s0 of
           s1 -> case writeWord8OffAddr# base# (off# +# 1#) (wordToWord8# (plusWord# 48## r#)) s1 of
             s2 -> (# s2, off# +# 2# #)
  | otherwise = go v# off# s0
  where
    go w# i# s =
      let q# = w# `quotWord#` 10##
          r# = w# `minusWord#` (q# `timesWord#` 10##)
      in case writeWord8OffAddr# base# i# (wordToWord8# (plusWord# 48## r#)) s of
           s1 -> case q# of
                   0## -> case reverseRange# base# off# i# s1 of
                            s2 -> (# s2, i# +# 1# #)
                   _   -> go q# (i# +# 1#) s1

encodeSignedDecInt# :: Int# -> Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
encodeSignedDecInt# x# base# off# s0
  | isTrue# (x# >=# 0#) = encodeUnsignedDecWord# (int2Word# x#) base# off# s0
  | otherwise =
      case writeWord8OffAddr# base# off# (wordToWord8# 45##) s0 of
        s1 -> encodeUnsignedDecWord# (int2Word# (negateInt# x#)) base# (off# +# 1#) s1

encodeUnsignedDecPaddedWord# :: Int# -> Word# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld
encodeUnsignedDecPaddedWord# width# v0# base# off# s0 = go (width# -# 1#) v0# s0
  where
    go i# w# s
      | isTrue# (i# <# 0#) = s
      | otherwise =
          let q# = w# `quotWord#` 10##
              r# = w# `minusWord#` (q# `timesWord#` 10##)
          in case writeWord8OffAddr# base# (off# +# i#) (wordToWord8# (plusWord# 48## r#)) s of
               s1 -> case q# of
                       0## -> pad (i# -# 1#) s1
                       _   -> go (i# -# 1#) q# s1
    pad j# s
      | isTrue# (j# <# 0#) = s
      | otherwise =
          case writeWord8OffAddr# base# (off# +# j#) (wordToWord8# 48##) s of
            s1 -> pad (j# -# 1#) s1

encodeUnsignedHexWord# :: Word# -> Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
encodeUnsignedHexWord# v# base# off# s0
  | isTrue# (v# `ltWord#` 16##) =
      case writeWord8OffAddr# base# off# (indexWord8OffAddr# "0123456789abcdef"# (word2Int# v#)) s0 of
        s1 -> (# s1, off# +# 1# #)
  | otherwise = go v# off# s0
  where
    go w# i# s =
      let q# = uncheckedShiftRL# w# 4#
          r# = w# `and#` 15##
      in case writeWord8OffAddr# base# i# (indexWord8OffAddr# "0123456789abcdef"# (word2Int# r#)) s of
           s1 -> case q# of
                   0## -> case reverseRange# base# off# i# s1 of
                            s2 -> (# s2, i# +# 1# #)
                   _   -> go q# (i# +# 1#) s1

-- | Encode signed number as decimal
encodeSignedDec :: (Eq a, Num a, Integral a) => a -> Ptr Word8 -> IO (Ptr Word8)
{-# INLINE encodeSignedDec #-}
encodeSignedDec !x (Ptr base#) = IO $ \s0 ->
  case fromIntegral x of
    I# x# -> case encodeSignedDecInt# x# base# 0# s0 of
      (# s1, n# #) -> (# s1, Ptr (plusAddr# base# n#) #)

-- | Encode positive number as decimal
encodeUnsignedDec :: (Eq a, Num a, Integral a) => a -> Ptr Word8 -> IO (Ptr Word8)
{-# INLINE encodeUnsignedDec #-}
encodeUnsignedDec !v (Ptr base#) = IO $ \s0 ->
  case fromIntegral v of
    W# v# -> case encodeUnsignedDecWord# v# base# 0# s0 of
      (# s1, n# #) -> (# s1, Ptr (plusAddr# base# n#) #)

encodeUnsignedDecPadded :: (Eq a, Num a, Integral a) => Int -> a -> Ptr Word8 -> IO ()
{-# INLINE encodeUnsignedDecPadded #-}
encodeUnsignedDecPadded (I# w#) !v (Ptr base#) = IO $ \s0 ->
  case fromIntegral v of
    W# v# -> case encodeUnsignedDecPaddedWord# w# v# base# 0# s0 of
      s1 -> (# s1, () #)

-- | Encode positive number as hexadecimal
encodeUnsignedHex :: (Eq a, Num a, Integral a, Bits a) => a -> Ptr Word8 -> IO (Ptr Word8)
{-# INLINE encodeUnsignedHex #-}
encodeUnsignedHex !v (Ptr base#) = IO $ \s0 ->
  case fromIntegral v of
    W# v# -> case encodeUnsignedHexWord# v# base# 0# s0 of
      (# s1, n# #) -> (# s1, Ptr (plusAddr# base# n#) #)


lower_hex_table :: Ptr Word16
lower_hex_table = Ptr
  "000102030405060708090a0b0c0d0e0f\
  \101112131415161718191a1b1c1d1e1f\
  \202122232425262728292a2b2c2d2e2f\
  \303132333435363738393a3b3c3d3e3f\
  \404142434445464748494a4b4c4d4e4f\
  \505152535455565758595a5b5c5d5e5f\
  \606162636465666768696a6b6c6d6e6f\
  \707172737475767778797a7b7c7d7e7f\
  \808182838485868788898a8b8c8d8e8f\
  \909192939495969798999a9b9c9d9e9f\
  \a0a1a2a3a4a5a6a7a8a9aaabacadaeaf\
  \b0b1b2b3b4b5b6b7b8b9babbbcbdbebf\
  \c0c1c2c3c4c5c6c7c8c9cacbcccdcecf\
  \d0d1d2d3d4d5d6d7d8d9dadbdcdddedf\
  \e0e1e2e3e4e5e6e7e8e9eaebecedeeef\
  \f0f1f2f3f4f5f6f7f8f9fafbfcfdfeff"#

digit_pairs_table :: Ptr Word16
digit_pairs_table = Ptr
  "00010203040506070809\
  \10111213141516171819\
  \20212223242526272829\
  \30313233343536373839\
  \40414243444546474849\
  \50515253545556575859\
  \60616263646566676869\
  \70717273747576777879\
  \80818283848586878889\
  \90919293949596979899"#
