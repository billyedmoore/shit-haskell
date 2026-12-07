{-# LANGUAGE BangPatterns, CPP, MagicHash, UnboxedTuples #-}

-- |
-- Module      : Data.Text.Internal.Unsafe.Char
-- Copyright   : (c) 2008, 2009 Tom Harper,
--               (c) 2009, 2010 Bryan O'Sullivan,
--               (c) 2009 Duncan Coutts
--
-- License     : BSD-style
-- Maintainer  : bos@serpentine.com
-- Stability   : experimental
-- Portability : GHC
--
-- /Warning/: this is an internal module, and does not have a stable
-- API or name. Functions in this module may not check or enforce
-- preconditions expected by public modules. Use at your own risk!
--
-- Fast character manipulation functions.
module Data.Text.Internal.Unsafe.Char
    (
      ord
    , unsafeChr16
    , unsafeChr8
    , unsafeChr32
    , unsafeWrite
    , unsafeWrite#
    ) where

import GHC.ST (ST(..))
import GHC.Exts
  ( Char(..), Char#, Int(..), Int#, MutableByteArray#, State#
  , chr#, int2Word#, ord#, word2Int#, (+#), (<#), isTrue#
  , and#, plusWord#, uncheckedShiftRL#, writeWord8Array#
  )
import GHC.Word (Word8(..), Word16(..), Word32(..))
import qualified Data.Text.Array as A
import Data.Text.Internal.PrimCompat ( word8ToWord#, word16ToWord#, word32ToWord#, wordToWord8# )
#if defined(ASSERTS)
import GHC.Stack (HasCallStack)
#endif

ord :: Char -> Int
ord (C# c#) = I# (ord# c#)
{-# INLINE ord #-}

-- | @since 2.0
unsafeChr16 :: Word16 -> Char
unsafeChr16 (W16# w#) = C# (chr# (word2Int# (word16ToWord# w#)))
{-# INLINE unsafeChr16 #-}

unsafeChr8 :: Word8 -> Char
unsafeChr8 (W8# w#) = C# (chr# (word2Int# (word8ToWord# w#)))
{-# INLINE unsafeChr8 #-}

unsafeChr32 :: Word32 -> Char
unsafeChr32 (W32# w#) = C# (chr# (word2Int# (word32ToWord# w#)))
{-# INLINE unsafeChr32 #-}

-- | Unboxed UTF-8 character writer directly into a 'MutableByteArray#'.
unsafeWrite# :: MutableByteArray# s -> Int# -> Char# -> State# s -> (# State# s, Int# #)
unsafeWrite# mba# i# c# s0 =
  let !n# = ord# c#
  in if isTrue# (n# <# 0x80#)
       then case writeWord8Array# mba# i# (wordToWord8# (int2Word# n#)) s0 of
              s1 -> (# s1, 1# #)
       else if isTrue# (n# <# 0x800#)
         then let !w# = int2Word# n#
                  !b0# = wordToWord8# (uncheckedShiftRL# w# 6# `plusWord#` 0xC0##)
                  !b1# = wordToWord8# ((w# `and#` 0x3F##) `plusWord#` 0x80##)
              in case writeWord8Array# mba# i# b0# s0 of
                   s1 -> case writeWord8Array# mba# (i# +# 1#) b1# s1 of
                     s2 -> (# s2, 2# #)
       else if isTrue# (n# <# 0x10000#)
         then let !w# = int2Word# n#
                  !b0# = wordToWord8# (uncheckedShiftRL# w# 12# `plusWord#` 0xE0##)
                  !b1# = wordToWord8# ((uncheckedShiftRL# w# 6# `and#` 0x3F##) `plusWord#` 0x80##)
                  !b2# = wordToWord8# ((w# `and#` 0x3F##) `plusWord#` 0x80##)
              in case writeWord8Array# mba# i# b0# s0 of
                   s1 -> case writeWord8Array# mba# (i# +# 1#) b1# s1 of
                     s2 -> case writeWord8Array# mba# (i# +# 2#) b2# s2 of
                       s3 -> (# s3, 3# #)
       else let !w# = int2Word# n#
                !b0# = wordToWord8# (uncheckedShiftRL# w# 18# `plusWord#` 0xF0##)
                !b1# = wordToWord8# ((uncheckedShiftRL# w# 12# `and#` 0x3F##) `plusWord#` 0x80##)
                !b2# = wordToWord8# ((uncheckedShiftRL# w# 6# `and#` 0x3F##) `plusWord#` 0x80##)
                !b3# = wordToWord8# ((w# `and#` 0x3F##) `plusWord#` 0x80##)
            in case writeWord8Array# mba# i# b0# s0 of
                 s1 -> case writeWord8Array# mba# (i# +# 1#) b1# s1 of
                   s2 -> case writeWord8Array# mba# (i# +# 2#) b2# s2 of
                     s3 -> case writeWord8Array# mba# (i# +# 3#) b3# s3 of
                       s4 -> (# s4, 4# #)
{-# INLINE unsafeWrite# #-}

-- | Write a character into the array at the given offset.  Returns
-- the number of 'Word8's written.
unsafeWrite ::
#if defined(ASSERTS)
    HasCallStack =>
#endif
    A.MArray s -> Int -> Char -> ST s Int
unsafeWrite (A.MutableByteArray mba#) (I# i#) (C# c#) = ST $ \s0 ->
  case unsafeWrite# mba# i# c# s0 of
    (# s1, d# #) -> (# s1, I# d# #)
{-# INLINE unsafeWrite #-}
