{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types
import Foreign.C.String

foreign import ccall safe "abs" c_abs_safe :: CInt -> IO CInt
foreign import ccall unsafe "abs" c_abs_unsafe :: CInt -> CInt
foreign import ccall unsafe "strlen" c_strlen :: CString -> IO CSize
foreign import ccall unsafe "sin" c_sin :: CDouble -> CDouble
foreign import ccall unsafe "cos" c_cos :: CDouble -> CDouble

main :: IO ()
main = do
  a <- c_abs_safe (-42)
  let b = c_abs_unsafe (-99)
  len <- withCString "haskell-ffi" c_strlen
  let trig = round ((c_sin 0.0 + c_cos 0.0) * 1000) :: Int
  print (a, b, len, trig)
