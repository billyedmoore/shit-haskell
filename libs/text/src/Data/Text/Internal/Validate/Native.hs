{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Native implementation of 'Data.Text.Internal.Validate'.
module Data.Text.Internal.Validate.Native
  ( isValidUtf8ByteStringHaskell
  , isValidUtf8ByteArrayHaskell
  ) where

import Data.Array.Byte (ByteArray(ByteArray))
import Data.ByteString.Internal (ByteString(..), accursedUnutterablePerformIO)
import GHC.Exts
  ( Int(I#), (+#), (>=#), isTrue#, ltWord#, touch#
  , indexWord8OffAddr#, indexWord8Array#
  )
import GHC.ForeignPtr (ForeignPtr(..))
import GHC.IO (IO(..))
import GHC.Word (Word8(W8#))
import Data.Text.Internal.PrimCompat (word8ToWord#)
import Data.Text.Internal.Encoding.Utf8 (CodePoint(..),DecoderResult(..),utf8DecodeStart,utf8DecodeContinue)

-- | Native implementation of 'Data.Text.Internal.Validate.isValidUtf8ByteString'.
isValidUtf8ByteStringHaskell :: ByteString -> Bool
isValidUtf8ByteStringHaskell (BS (ForeignPtr base# guts) (I# len#)) =
  accursedUnutterablePerformIO $ IO $ \s0 ->
    let start ix#
          | isTrue# (ix# >=# len#) = case touch# guts s0 of s1 -> (# s1, True #)
          | otherwise =
              let !b# = indexWord8OffAddr# base# ix#
              in if isTrue# (word8ToWord# b# `ltWord#` 0x80##)
                   then start (ix# +# 1#)
                   else case utf8DecodeStart (W8# b#) of
                     Accept{} -> start (ix# +# 1#)
                     Reject{} -> case touch# guts s0 of s1 -> (# s1, False #)
                     Incomplete st _ -> step (ix# +# 1#) st
        step ix# !st
          | isTrue# (ix# >=# len#) = case touch# guts s0 of s1 -> (# s1, False #)
          | otherwise =
              let !b# = indexWord8OffAddr# base# ix#
              in case utf8DecodeContinue (W8# b#) st (CodePoint 0) of
                Accept{} -> start (ix# +# 1#)
                Reject{} -> case touch# guts s0 of s1 -> (# s1, False #)
                Incomplete st' _ -> step (ix# +# 1#) st'
    in start 0#

-- | Native implementation of
-- 'Data.Text.Internal.Validate.isValidUtf8ByteArrayUnpinned'
-- and 'Data.Text.Internal.Validate.isValidUtf8ByteArrayPinned'.
isValidUtf8ByteArrayHaskell ::
     ByteArray -- ^ Bytes
  -> Int -- ^ Offset
  -> Int -- ^ Length
  -> Bool
isValidUtf8ByteArrayHaskell (ByteArray b#) (I# off#) (I# len#) = start off#
  where
    !end# = off# +# len#
    start ix#
      | isTrue# (ix# >=# end#) = True
      | otherwise =
          let !w# = indexWord8Array# b# ix#
          in if isTrue# (word8ToWord# w# `ltWord#` 0x80##)
               then start (ix# +# 1#)
               else case utf8DecodeStart (W8# w#) of
                 Accept{} -> start (ix# +# 1#)
                 Reject{} -> False
                 Incomplete st _ -> step (ix# +# 1#) st
    step ix# !st
      | isTrue# (ix# >=# end#) = False
      | otherwise =
          let !w# = indexWord8Array# b# ix#
          in case utf8DecodeContinue (W8# w#) st (CodePoint 0) of
            Accept{} -> start (ix# +# 1#)
            Reject{} -> False
            Incomplete st' _ -> step (ix# +# 1#) st'
