{-# LANGUAGE ForeignFunctionInterface, MagicHash #-}
module Main where

import Foreign.C.Types
import GHC.Exts (ByteArray#)

-- Using ByteArray# in an FFI import without UnliftedFFITypes must be rejected.
foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: ByteArray# -> ByteArray# -> CSize -> CInt

main :: IO ()
main = pure ()
