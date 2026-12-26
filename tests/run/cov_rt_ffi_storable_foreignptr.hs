{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types
import Foreign.C.String (withCString)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable
import Data.Word (Word8)

foreign import ccall unsafe "string.h strlen" c_strlen :: Ptr CChar -> IO CSize
foreign import ccall unsafe "string.h memcmp" c_memcmp :: Ptr Word8 -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "string.h memset" c_memset :: Ptr Word8 -> CInt -> CSize -> IO (Ptr Word8)
foreign import ccall safe   "stdlib.h abs"    c_abs_safe :: CInt -> IO CInt
foreign import ccall unsafe "math.h sqrt"     c_sqrt :: CDouble -> CDouble

data Point = Point !Int !Double deriving (Eq, Show)

instance Storable Point where
  sizeOf _ = 16
  alignment _ = 8
  peek p = do
    x <- peekByteOff p 0
    y <- peekByteOff p 8
    pure (Point x y)
  poke p (Point x y) = do
    pokeByteOff p 0 x
    pokeByteOff p 8 y

main :: IO ()
main = do
  -- C string + safe/unsafe FFI
  len <- withCString "hello-ffi-world" c_strlen
  a <- c_abs_safe (-42)
  print (len, a, c_sqrt 25.0)
  -- Storable custom struct + alloca + array roundtrip
  pRes <- alloca $ \ptr -> do
    poke ptr (Point 123 4.5)
    peek ptr
  print pRes
  arrRes <- withArray [Point 1 1.5, Point 2 2.5, Point 3 3.5] $ \ptr -> do
    p2 <- peekElemOff ptr 1
    pokeElemOff ptr 1 (Point 20 20.5)
    xs <- peekArray 3 ptr
    pure (p2, xs)
  print arrRes
  -- ForeignPtr + memset + memcmp
  fp1 <- mallocForeignPtrBytes 8
  fp2 <- mallocForeignPtrBytes 8
  cmp <- withForeignPtr fp1 $ \p1 ->
    withForeignPtr fp2 $ \p2 -> do
      _ <- c_memset p1 66 8
      _ <- c_memset p2 66 8
      c0 <- c_memcmp p1 p2 8
      pokeByteOff p2 4 (67 :: Word8)
      c1 <- c_memcmp p1 p2 8
      bytes <- peekArray 8 p2
      pure (signum c0, signum c1, bytes)
  print cmp
  allocaBytes 4 $ \p -> do
    pokeByteOff p 0 (10 :: Word8)
    pokeByteOff p 1 (20 :: Word8)
    b0 <- peekByteOff p 0 :: IO Word8
    b1 <- peekByteOff p 1 :: IO Word8
    print (b0, b1)
