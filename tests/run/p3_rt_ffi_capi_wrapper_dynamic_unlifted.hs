{-# LANGUAGE CApiFFI, ForeignFunctionInterface, InterruptibleFFI, MagicHash, UnboxedTuples, UnliftedFFITypes #-}
module Main where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types
import Foreign.Marshal.Array (withArray, peekArray)
import Foreign.Ptr
import Foreign.Storable (peek, sizeOf)
import GHC.Exts
import GHC.IO (IO(..))

-- Covers CApiFFI, InterruptibleFFI, UnliftedFFITypes (ByteArray# /
-- MutableByteArray#), foreign import ccall "wrapper", "dynamic", and "&".

foreign import capi "math.h fabs" c_fabs :: CDouble -> CDouble
foreign import capi "stdlib.h abs" c_abs :: CInt -> CInt
foreign import capi "string.h strlen" c_strlen :: CString -> IO CSize
foreign import ccall interruptible "unistd.h getpid" c_getpid :: IO CInt

foreign import ccall unsafe "string.h memset"
  c_memset_mba :: MutableByteArray# RealWorld -> CInt -> CSize -> IO (Ptr ())
foreign import ccall unsafe "string.h memcmp"
  c_memcmp_ba :: ByteArray# -> ByteArray# -> CSize -> CInt

type Cmp = Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall "wrapper" mkCmp :: Cmp -> IO (FunPtr Cmp)
foreign import ccall "stdlib.h qsort"
  c_qsort :: Ptr CInt -> CSize -> CSize -> FunPtr Cmp -> IO ()

foreign import ccall "&labs" p_labs :: FunPtr (CLong -> CLong)
foreign import ccall "dynamic" callLabs :: FunPtr (CLong -> CLong) -> CLong -> CLong

main :: IO ()
main = do
  -- 1. CApiFFI + InterruptibleFFI
  print (c_fabs (-3.75), c_abs (-42))
  len <- withCString "haskell-ffi" c_strlen
  pid <- c_getpid
  print (len, pid > 0)

  -- 2. UnliftedFFITypes: memset on MutableByteArray#, memcmp on ByteArray#
  cmpRes <- IO $ \s0 ->
    case newPinnedByteArray# 16# s0 of { (# s1, mba1 #) ->
    case newPinnedByteArray# 16# s1 of { (# s2, mba2 #) ->
    case unIO (c_memset_mba mba1 65 16) s2 of { (# s3, _ #) ->
    case unIO (c_memset_mba mba2 65 16) s3 of { (# s4, _ #) ->
    case unsafeFreezeByteArray# mba1 s4 of { (# s5, ba1 #) ->
    case unsafeFreezeByteArray# mba2 s5 of { (# s6, ba2 #) ->
    (# s6, c_memcmp_ba ba1 ba2 16 #)
    }}}}}}
  print cmpRes

  -- 3. Dynamic call via &labs
  print (callLabs p_labs (-123456))

  -- 4. Wrapper callback passed to qsort (descending order)
  cb <- mkCmp $ \pa pb -> do
    a <- peek pa
    b <- peek pb
    pure (if a > b then -1 else if a < b then 1 else 0)
  withArray ([3, 1, 4, 1, 5, 9, 2] :: [CInt]) $ \arr -> do
    c_qsort arr 7 (fromIntegral (sizeOf (0 :: CInt))) cb
    sorted <- peekArray 7 arr
    print sorted
  freeHaskellFunPtr cb
  where
    unIO (IO f) = f
