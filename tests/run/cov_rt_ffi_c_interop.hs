{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types
import Foreign.C.String (CString, withCString, withCStringLen, peekCString, peekCStringLen)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArray, peekArray, copyArray)
import Foreign.Ptr (Ptr, nullPtr, plusPtr, castPtr)
import Foreign.Storable (peek, poke, sizeOf)
import Data.Word (Word8)

foreign import ccall unsafe "string.h strlen"
  c_strlen :: CString -> IO CSize

foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: Ptr () -> Ptr () -> CSize -> IO CInt

foreign import ccall unsafe "stdlib.h strtol"
  c_strtol :: CString -> Ptr CString -> CInt -> IO CLong

foreign import ccall safe "stdlib.h abs"
  c_abs :: CInt -> IO CInt

main :: IO ()
main = do
  -- CString / CStringLen roundtrips including embedded NUL
  s1 <- withCString "hello\tffi" $ \cs -> do
    len <- c_strlen cs
    txt <- peekCString cs
    pure (len, txt)
  s2 <- withCStringLen "ab\0cd" peekCStringLen
  print (s1, length s2, s2)

  -- strtol with endptr out-parameter via alloca
  parsed <- withCString "  -0x2a_rest" $ \cs ->
    alloca $ \endPtr -> do
      val <- c_strtol cs endPtr 0
      restPtr <- peek endPtr
      rest <- peekCString restPtr
      pure (val, rest)
  print parsed

  -- safe ccall abs
  a1 <- c_abs (-12345)
  a2 <- c_abs 678
  print (a1, a2)

  -- Byte-level buffer copy and memcmp
  let bs1 = [10, 20, 30, 40, 50 :: Word8]
      bs2 = [10, 20, 31, 40, 50 :: Word8]
  cmpRes <- withArray bs1 $ \p1 ->
    withArray bs2 $ \p2 ->
      allocaBytes 5 $ \buf -> do
        copyArray buf p1 5
        eq0 <- c_memcmp (castPtr p1) (castPtr buf) 5
        lt0 <- c_memcmp (castPtr p1) (castPtr p2) 5
        gt0 <- c_memcmp (castPtr p2) (castPtr p1) 5
        out <- peekArray 5 buf
        poke (buf `plusPtr` 2) (99 :: Word8)
        v2 <- peek (buf `plusPtr` 2) :: IO Word8
        pure (signum eq0, signum lt0, signum gt0, out, v2, p1 == nullPtr)
  print cmpRes
