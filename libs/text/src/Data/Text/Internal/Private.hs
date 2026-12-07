{-# LANGUAGE BangPatterns, CPP, MagicHash, RankNTypes, UnboxedTuples #-}

-- |
-- Module      : Data.Text.Internal.Private
-- Copyright   : (c) 2011 Bryan O'Sullivan
--
-- License     : BSD-style
-- Maintainer  : bos@serpentine.com
-- Stability   : experimental
-- Portability : GHC

module Data.Text.Internal.Private
    (
      runText
    , span_
    , spanAscii_
    ) where

import Control.Monad.ST (ST, runST)
import Data.Text.Internal (Text(..), text)
import Data.Text.Unsafe (iterArray#)
import qualified Data.Text.Array as A
import Data.Word (Word8)
import GHC.Exts (Char(..), Int(..), (+#), (-#), (<#), isTrue#, indexWord8Array#)
import GHC.Word (Word8(..))

#if defined(ASSERTS)
import GHC.Stack (HasCallStack)
#endif

span_ :: (Char -> Bool) -> Text -> (# Text, Text #)
span_ p (Text arr (I# off#) (I# len#)) = (# hd, tl #)
  where !end# = off# +# len#
        !k# = loop off#
        !k  = I# (k# -# off#)
        hd = text arr (I# off#) k
        tl = text arr (I# k#) (I# (end# -# k#))
        loop i#
          | isTrue# (i# <# end#) =
              case iterArray# arr i# of
                (# c#, d# #) -> if p (C# c#) then loop (i# +# d#) else i#
          | otherwise = i#
{-# INLINE span_ #-}

-- | For the sake of performance this function does not check
-- that a char is in ASCII range; it is a responsibility of @p@.
--
-- @since 2.0
spanAscii_ :: (Word8 -> Bool) -> Text -> (# Text, Text #)
spanAscii_ p (Text arr@(A.ByteArray ba#) (I# off#) (I# len#)) = (# hd, tl #)
  where !end# = off# +# len#
        !k# = loop off#
        !k  = I# (k# -# off#)
        hd = text arr (I# off#) k
        tl = text arr (I# k#) (I# (end# -# k#))
        loop i#
          | isTrue# (i# <# end#) && p (W8# (indexWord8Array# ba# i#)) = loop (i# +# 1#)
          | otherwise = i#
{-# INLINE spanAscii_ #-}

runText ::
#if defined(ASSERTS)
  HasCallStack =>
#endif
  (forall s. (A.MArray s -> Int -> ST s Text) -> ST s Text) -> Text
runText act = runST (act $ \ !marr !len -> do
                             A.shrinkM marr len
                             arr <- A.unsafeFreeze marr
                             return $! text arr 0 len)
{-# INLINE runText #-}
