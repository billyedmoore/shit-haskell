{-# LANGUAGE CApiFFI, InterruptibleFFI #-}
module Main where

import Foreign.C.String
import Foreign.C.Types

foreign import capi "math.h fabs" c_fabs :: CDouble -> CDouble
foreign import capi "string.h strlen" c_capi_strlen :: CString -> IO CSize
foreign import ccall interruptible "abs" c_int_abs :: CInt -> IO CInt

main :: IO ()
main = do
  n <- withCString "capi-test" c_capi_strlen
  a <- c_int_abs (-77)
  print (c_fabs (-3.25), n, a)
