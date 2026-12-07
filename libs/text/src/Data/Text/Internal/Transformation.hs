{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

-- |
-- Module      : Data.Text.Internal.Transformation
-- Copyright   : (c) 2008, 2009 Tom Harper,
--               (c) 2009, 2010 Bryan O'Sullivan,
--               (c) 2009 Duncan Coutts
--
-- License     : BSD-style
-- Maintainer  : bos@serpentine.com
-- Stability   : experimental
-- Portability : GHC
--
-- This module holds functions shared between the strict and lazy implementations of @Text@ transformations.

module Data.Text.Internal.Transformation
  ( mapNonEmpty
  , toCaseFoldNonEmpty
  , toLowerNonEmpty
  , toUpperNonEmpty
  , toTitleNonEmpty
  , filter_
  ) where

import Prelude (Char, Bool(..), Int,
                Ord(..),
                Monad(..), pure,
                (+), (-), ($), (&&), (||), (==),
                not, return, otherwise, fromIntegral, (/=), const)
import Data.Bits ((.&.), shiftR, shiftL)
import Data.Char (isLetter, isSpace, ord)
import Control.Monad.ST (ST, runST)
import qualified Data.Text.Array as A
import Data.Text.Internal.Encoding.Utf8 (utf8LengthByLeader, chr2, chr3, chr4)
import Data.Text.Internal.Fusion.CaseMapping (foldMapping, lowerMapping, upperMapping, titleMapping)
import Data.Text.Internal (Text(..), safe)
import Data.Text.Internal.PrimCompat (word8ToWord#)
import Data.Text.Internal.Unsafe.Char (unsafeWrite, unsafeWrite#, unsafeChr8)
import qualified Prelude as P
import Data.Text.Unsafe (iterArray#)
import Data.Word (Word8)
import GHC.ST (ST(..))
import GHC.Word (Word8(..))
import qualified GHC.Exts as Exts
import GHC.Exts
  ( (+#), (-#), (>=#), (>#), (<#), isTrue#
  , chr#, word2Int#, ltWord#
  , indexWord8Array#, writeWord8Array#
  , newByteArray#, resizeMutableByteArray#, shrinkMutableByteArray#, unsafeFreezeByteArray#
  )
import GHC.Int (Int64(..))

-- | /O(n)/ 'map' @f@ @t@ is the 'Text' obtained by applying @f@ to
-- each element of @t@.
-- Assume that the @Text@ is non-empty. The returned @Text@ is guaranteed to be non-empty.
mapNonEmpty :: (Char -> Char) -> Text -> Text
mapNonEmpty f = go
  where
    go (Text src (Exts.I# o#) (Exts.I# l#)) = runST $ ST $ \s0 ->
      let !end# = o# +# l#
          !initCap# = l# +# 4#
          outer :: forall s. Exts.MutableByteArray# s -> Exts.Int# -> Exts.Int# -> Exts.Int# -> Exts.State# s -> (# Exts.State# s, Text #)
          outer mba# dstLen# = inner
            where
              inner srcOff# dstOff# s
                | isTrue# (srcOff# >=# end#) =
                  case shrinkMutableByteArray# mba# dstOff# s of
                    s1 -> case unsafeFreezeByteArray# mba# s1 of
                      (# s2, ba# #) -> (# s2, Text (A.ByteArray ba#) 0 (Exts.I# dstOff#) #)
                | isTrue# ((dstOff# +# 4#) ># dstLen#) =
                  let !dstLen'# = dstLen# +# (end# -# srcOff#) +# 4#
                  in case resizeMutableByteArray# mba# dstLen'# s of
                       (# s1, mba'# #) -> outer mba'# dstLen'# srcOff# dstOff# s1
                | otherwise =
                  case iterArray# src srcOff# of
                    (# c#, d# #) ->
                      case safe (f (Exts.C# c#)) of
                        Exts.C# c'# ->
                          case unsafeWrite# mba# dstOff# c'# s of
                            (# s1, d'# #) -> inner (srcOff# +# d#) (dstOff# +# d'#) s1
      in case newByteArray# initCap# s0 of
           (# s1, mba0# #) -> outer mba0# initCap# o# 0# s1
{-# INLINE mapNonEmpty #-}

caseConvert :: (Word8 -> Word8) -> (Exts.Char# -> _ {- unboxed Int64 -}) -> Text -> Text
caseConvert ascii remap (Text (A.ByteArray ba#) (Exts.I# o#) (Exts.I# l#)) = runST $ ST $ \s0 ->
  -- Case conversion of a single code point may produce up to 3 code-points,
  -- each up to 4 bytes, so 12 in total.
  let !end# = o# +# l#
      !initCap# = l# +# 12#
      outer :: forall s. Exts.MutableByteArray# s -> Exts.Int# -> Exts.Int# -> Exts.Int# -> Exts.State# s -> (# Exts.State# s, Text #)
      outer mba# dstLen# = inner
        where
          inner srcOff# dstOff# s
            | isTrue# (srcOff# >=# end#) =
              case shrinkMutableByteArray# mba# dstOff# s of
                s1 -> case unsafeFreezeByteArray# mba# s1 of
                  (# s2, outBa# #) -> (# s2, Text (A.ByteArray outBa#) 0 (Exts.I# dstOff#) #)
            | isTrue# ((dstOff# +# 12#) ># dstLen#) =
              let !rem# = end# -# srcOff#
                  !grow# = if isTrue# (rem# ># 12#) then rem# else 12#
                  !dstLen'# = dstLen# +# grow#
              in case resizeMutableByteArray# mba# dstLen'# s of
                   (# s1, mba'# #) -> outer mba'# dstLen'# srcOff# dstOff# s1
            | otherwise =
              let !m0# = indexWord8Array# ba# srcOff#
              in if isTrue# (word8ToWord# m0# `ltWord#` 0x80##)
                   then case ascii (W8# m0#) of
                          W8# w'# -> case writeWord8Array# mba# dstOff# w'# s of
                            s1 -> inner (srcOff# +# 1#) (dstOff# +# 1#) s1
                   else let !m0 = W8# m0#
                            !d = utf8LengthByLeader m0
                        in case d of
                          2 ->
                            let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                !(Exts.C# c) = chr2 m0 (W8# m1#)
                            in case I64# (remap c) of
                                 0 -> case writeWord8Array# mba# dstOff# m0# s of
                                        s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                          s2 -> inner (srcOff# +# 2#) (dstOff# +# 2#) s2
                                 i -> case writeMapping# mba# i dstOff# s of
                                        (# s1, dstOff'# #) -> inner (srcOff# +# 2#) dstOff'# s1
                          3 ->
                            let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                !m2# = indexWord8Array# ba# (srcOff# +# 2#)
                                !(Exts.C# c) = chr3 m0 (W8# m1#) (W8# m2#)
                            in case I64# (remap c) of
                                 0 -> case writeWord8Array# mba# dstOff# m0# s of
                                        s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                          s2 -> case writeWord8Array# mba# (dstOff# +# 2#) m2# s2 of
                                            s3 -> inner (srcOff# +# 3#) (dstOff# +# 3#) s3
                                 i -> case writeMapping# mba# i dstOff# s of
                                        (# s1, dstOff'# #) -> inner (srcOff# +# 3#) dstOff'# s1
                          _ ->
                            let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                !m2# = indexWord8Array# ba# (srcOff# +# 2#)
                                !m3# = indexWord8Array# ba# (srcOff# +# 3#)
                                !(Exts.C# c) = chr4 m0 (W8# m1#) (W8# m2#) (W8# m3#)
                            in case I64# (remap c) of
                                 0 -> case writeWord8Array# mba# dstOff# m0# s of
                                        s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                          s2 -> case writeWord8Array# mba# (dstOff# +# 2#) m2# s2 of
                                            s3 -> case writeWord8Array# mba# (dstOff# +# 3#) m3# s3 of
                                              s4 -> inner (srcOff# +# 4#) (dstOff# +# 4#) s4
                                 i -> case writeMapping# mba# i dstOff# s of
                                        (# s1, dstOff'# #) -> inner (srcOff# +# 4#) dstOff'# s1
  in case newByteArray# initCap# s0 of
       (# s1, mba0# #) -> outer mba0# initCap# o# 0# s1

{-# INLINE caseConvert #-}

writeMapping# :: Exts.MutableByteArray# s -> Int64 -> Exts.Int# -> Exts.State# s -> (# Exts.State# s, Exts.Int# #)
writeMapping# _ 0 dstOff# s = (# s, dstOff# #)
writeMapping# mba# i dstOff# s =
  let !(Exts.C# ch#, j) = chopOffChar i
  in case unsafeWrite# mba# dstOff# ch# s of
       (# s1, d# #) -> writeMapping# mba# j (dstOff# +# d#) s1

writeMapping :: A.MArray s -> Int64 -> Int -> ST s Int
writeMapping (A.MutableByteArray mba#) i (Exts.I# dstOff#) = ST $ \s ->
  case writeMapping# mba# i dstOff# s of
    (# s1, dstOff'# #) -> (# s1, Exts.I# dstOff'# #)
{-# INLINE writeMapping #-}

chopOffChar :: Int64 -> (Char, Int64)
chopOffChar ab = (chr a, ab `shiftR` 21)
  where
    chr (Exts.I# n) = Exts.C# (Exts.chr# n)
    mask = (1 `shiftL` 21) - 1
    a = P.fromIntegral $ ab .&. mask
{-# INLINE chopOffChar #-}

-- | /O(n)/ Convert a string to folded case.
-- Assume that the @Text@ is non-empty. The returned @Text@ is guaranteed to be non-empty.
toCaseFoldNonEmpty :: Text -> Text
toCaseFoldNonEmpty  = \xs -> caseConvert asciiToLower foldMapping xs
{-# INLINE toCaseFoldNonEmpty #-}

-- | /O(n)/ Convert a string to lower case, using simple case
-- conversion.
-- Assume that the @Text@ is non-empty. The returned @Text@ is guaranteed to be non-empty.
toLowerNonEmpty :: Text -> Text
toLowerNonEmpty = \xs -> caseConvert asciiToLower lowerMapping xs
{-# INLINE toLowerNonEmpty #-}

-- | /O(n)/ Convert a string to upper case, using simple case
-- conversion.
-- Assume that the @Text@ is non-empty. The returned @Text@ is guaranteed to be non-empty.
toUpperNonEmpty :: Text -> Text
toUpperNonEmpty = \xs -> caseConvert asciiToUpper upperMapping xs
{-# INLINE toUpperNonEmpty #-}

asciiToLower :: Word8 -> Word8
asciiToLower w = if w - 65 <= 25 then w + 32 else w
{-# INLINE asciiToLower #-}

asciiToUpper :: Word8 -> Word8
asciiToUpper w = if w - 97 <= 25 then w - 32 else w
{-# INLINE asciiToUpper #-}

isAsciiLetter :: Word8 -> Bool
isAsciiLetter w = w - 65 <= 25 || w - 97 <= 25
{-# INLINE isAsciiLetter #-}

isAsciiSpace :: Word8 -> Bool
isAsciiSpace w = w .&. 0x50 == 0 && w < 0x80 && (w == 0x20 || w - 0x09 < 5)
{-# INLINE isAsciiSpace #-}

-- | /O(n)/ Convert a string to title case, see 'Data.Text.toTitle' for discussion.
-- Assume that the @Text@ is non-empty. The returned @Text@ is guaranteed to be non-empty.
toTitleNonEmpty :: Text -> Text
toTitleNonEmpty (Text src o l) = runST $ do
  -- Case conversion a single code point may produce up to 3 code-points,
  -- each up to 4 bytes, so 12 in total.
  dst <- A.new (l + 12)
  outer dst l o 0 False
  where
    outer :: forall s. A.MArray s -> Int -> Int -> Int -> Bool -> ST s Text
    outer !dst !dstLen = inner
      where
        inner !srcOff !dstOff !mode
          | srcOff >= o + l = do
            A.shrinkM dst dstOff
            arr <- A.unsafeFreeze dst
            return (Text arr 0 dstOff)
          | dstOff + 12 > dstLen = do
            -- Ensure to extend the buffer by at least 12 bytes.
            let !dstLen' = dstLen + max 12 (l + o - srcOff)
            dst' <- A.resizeM dst dstLen'
            outer dst' dstLen' srcOff dstOff mode
          -- If a character is to remain unchanged, no need to decode Char back into UTF8,
          -- just copy bytes from input.
          | otherwise = do
            let !m0 = A.unsafeIndex src srcOff
            if m0 < 0x80
              then do
                let !(mode', m0') = asciiAdvance mode m0
                A.unsafeWrite dst dstOff m0'
                inner (srcOff + 1) (dstOff + 1) mode'
              else case utf8LengthByLeader m0 of
                2 -> do
                  let !m1 = A.unsafeIndex src (srcOff + 1)
                      !(Exts.C# c) = chr2 m0 m1
                      !(# mode', c' #) = advance (\_ -> m0 == 0xC2 && m1 == 0xA0) mode c
                  dstOff' <- case I64# c' of
                    0 -> do
                      A.unsafeWrite dst dstOff m0
                      A.unsafeWrite dst (dstOff + 1) m1
                      pure $ dstOff + 2
                    i -> writeMapping dst i dstOff
                  inner (srcOff + 2) dstOff' mode'
                3 -> do
                  let !m1 = A.unsafeIndex src (srcOff + 1)
                      !m2 = A.unsafeIndex src (srcOff + 2)
                      !(Exts.C# c) = chr3 m0 m1 m2
                      isSpace3 ch
                        =  m0 == 0xE1 && m1 == 0x9A && m2 == 0x80
                        || m0 == 0xE2 && (m1 == 0x80 && isSpace (Exts.C# ch) || m1 == 0x81 && m2 == 0x9F)
                        || m0 == 0xE3 && m1 == 0x80 && m2 == 0x80
                      !(# mode', c' #) = advance isSpace3 mode c
                  dstOff' <- case I64# c' of
                    0 -> do
                      A.unsafeWrite dst dstOff m0
                      A.unsafeWrite dst (dstOff + 1) m1
                      A.unsafeWrite dst (dstOff + 2) m2
                      pure $ dstOff + 3
                    i -> writeMapping dst i dstOff
                  inner (srcOff + 3) dstOff' mode'
                _ -> do
                  let !m1 = A.unsafeIndex src (srcOff + 1)
                      !m2 = A.unsafeIndex src (srcOff + 2)
                      !m3 = A.unsafeIndex src (srcOff + 3)
                      !(Exts.C# c) = chr4 m0 m1 m2 m3
                      !(# mode', c' #) = advance (\_ -> False) mode c
                  dstOff' <- case I64# c' of
                    0 -> do
                      A.unsafeWrite dst dstOff m0
                      A.unsafeWrite dst (dstOff + 1) m1
                      A.unsafeWrite dst (dstOff + 2) m2
                      A.unsafeWrite dst (dstOff + 3) m3
                      pure $ dstOff + 4
                    i -> writeMapping dst i dstOff
                  inner (srcOff + 4) dstOff' mode'

        asciiAdvance :: Bool -> Word8 -> (Bool, Word8)
        asciiAdvance False w = (isAsciiLetter w, asciiToUpper w)
        asciiAdvance True w = (not (isAsciiSpace w), asciiToLower w)

        advance :: (Exts.Char# -> Bool) -> Bool -> Exts.Char# -> (# Bool, _ {- unboxed Int64 -} #)
        advance _ False c = (# isLetter (Exts.C# c), titleMapping c #)
        advance isSpaceChar True c = (# not (isSpaceChar c), lowerMapping c #)
        {-# INLINE advance #-}

-- | /O(n)/ 'filter_', applied to a continuation, a predicate and a @Text@,
-- calls the continuation with the @Text@ containing only the characters satisfying the predicate.
filter_ :: forall a. (A.Array -> Int -> Int -> a) -> (Char -> Bool) -> Text -> a
filter_ mkText p = go
  where
    go (Text (A.ByteArray ba#) (Exts.I# o#) (Exts.I# l#)) = runST $ ST $ \s0 ->
      let !end# = o# +# l#
          !initCap# = if isTrue# (l# <# 64#) then l# else 64#
          outer :: forall s. Exts.MutableByteArray# s -> Exts.Int# -> Exts.Int# -> Exts.Int# -> Exts.State# s -> (# Exts.State# s, a #)
          outer mba# dstLen# = inner
            where
              inner srcOff# dstOff# s
                | isTrue# (srcOff# >=# end#) =
                  case shrinkMutableByteArray# mba# dstOff# s of
                    s1 -> case unsafeFreezeByteArray# mba# s1 of
                      (# s2, outBa# #) -> (# s2, mkText (A.ByteArray outBa#) 0 (Exts.I# dstOff#) #)
                | isTrue# ((dstOff# +# 4#) ># dstLen#) =
                  let !rem# = end# -# srcOff#
                      !step# = if isTrue# (rem# <# dstLen#) then rem# else dstLen#
                      !grow# = if isTrue# (step# ># 4#) then step# else 4#
                      !dstLen'# = dstLen# +# grow#
                  in case resizeMutableByteArray# mba# dstLen'# s of
                       (# s1, mba'# #) -> outer mba'# dstLen'# srcOff# dstOff# s1
                | otherwise =
                  let !m0# = indexWord8Array# ba# srcOff#
                      !w0# = word8ToWord# m0#
                  in if isTrue# (w0# `ltWord#` 0x80##)
                       then if p (Exts.C# (chr# (word2Int# w0#)))
                              then case writeWord8Array# mba# dstOff# m0# s of
                                     s1 -> inner (srcOff# +# 1#) (dstOff# +# 1#) s1
                              else inner (srcOff# +# 1#) dstOff# s
                       else let !m0 = W8# m0#
                                !d = utf8LengthByLeader m0
                            in case d of
                              2 ->
                                let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                    !c = chr2 m0 (W8# m1#)
                                in if p c
                                     then case writeWord8Array# mba# dstOff# m0# s of
                                            s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                              s2 -> inner (srcOff# +# 2#) (dstOff# +# 2#) s2
                                     else inner (srcOff# +# 2#) dstOff# s
                              3 ->
                                let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                    !m2# = indexWord8Array# ba# (srcOff# +# 2#)
                                    !c = chr3 m0 (W8# m1#) (W8# m2#)
                                in if p c
                                     then case writeWord8Array# mba# dstOff# m0# s of
                                            s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                              s2 -> case writeWord8Array# mba# (dstOff# +# 2#) m2# s2 of
                                                s3 -> inner (srcOff# +# 3#) (dstOff# +# 3#) s3
                                     else inner (srcOff# +# 3#) dstOff# s
                              _ ->
                                let !m1# = indexWord8Array# ba# (srcOff# +# 1#)
                                    !m2# = indexWord8Array# ba# (srcOff# +# 2#)
                                    !m3# = indexWord8Array# ba# (srcOff# +# 3#)
                                    !c = chr4 m0 (W8# m1#) (W8# m2#) (W8# m3#)
                                in if p c
                                     then case writeWord8Array# mba# dstOff# m0# s of
                                            s1 -> case writeWord8Array# mba# (dstOff# +# 1#) m1# s1 of
                                              s2 -> case writeWord8Array# mba# (dstOff# +# 2#) m2# s2 of
                                                s3 -> case writeWord8Array# mba# (dstOff# +# 3#) m3# s3 of
                                                  s4 -> inner (srcOff# +# 4#) (dstOff# +# 4#) s4
                                     else inner (srcOff# +# 4#) dstOff# s
      in case newByteArray# initCap# s0 of
           (# s1, mba0# #) -> outer mba0# initCap# o# 0# s1
{-# INLINE filter_ #-}
