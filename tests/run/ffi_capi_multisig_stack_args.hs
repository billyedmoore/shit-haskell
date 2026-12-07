{-# LANGUAGE CApiFFI #-}

module Main where

import Foreign.C.String (peekCString, withCString)
import Foreign.C.Types (CChar, CDouble (..), CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)

-- Multiple CApiFFI imports for the same variadic symbol with distinct signatures (T4012),
-- >8 floating-point arguments spilling onto the C stack (T12134), and >6 integer arguments spilling.
foreign import capi unsafe "stdio.h snprintf"
  c_snprintf_i :: Ptr CChar -> CSize -> Ptr CChar -> CInt -> IO CInt

foreign import capi unsafe "stdio.h snprintf"
  c_snprintf_floats
    :: Ptr CChar -> CSize -> Ptr CChar
    -> CDouble -> CDouble -> CDouble -> CDouble -> CDouble
    -> CDouble -> CDouble -> CDouble -> CDouble -> CDouble
    -> CInt -> CInt
    -> IO CInt

foreign import capi unsafe "stdio.h snprintf"
  c_snprintf_ints
    :: Ptr CChar -> CSize -> Ptr CChar
    -> CInt -> CInt -> CInt -> CInt -> CInt
    -> CInt -> CInt -> CInt
    -> IO CInt

main :: IO ()
main = allocaBytes 256 $ \buf -> do
  withCString "val=%d" $ \fmt -> do
    n <- c_snprintf_i buf 256 fmt 42
    s <- peekCString buf
    print (n, s)
  withCString "%.1f %.1f %.1f %.1f %.1f %.1f %.1f %.1f %.1f %.1f | %d %d" $ \fmt -> do
    n <- c_snprintf_floats buf 256 fmt
           1.5 2.5 3.5 4.5 5.5 6.5 7.5 8.5 9.5 10.5
           11 22
    s <- peekCString buf
    print (n, s)
  withCString "%d %d %d %d %d %d %d %d" $ \fmt -> do
    n <- c_snprintf_ints buf 256 fmt 1 2 3 4 5 6 7 8
    s <- peekCString buf
    print (n, s)
