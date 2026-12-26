{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign.C.String
import Foreign.C.Types
import Foreign.Ptr

foreign import ccall "string.h strlen" c_strlen :: CString -> IO CSize
foreign import ccall "stdlib.h abs" c_abs :: CInt -> CInt
foreign import ccall "math.h floor" c_floor :: CDouble -> CDouble
foreign import ccall "&abs" p_abs :: FunPtr (CInt -> CInt)
foreign import ccall "dynamic" callAbs :: FunPtr (CInt -> CInt) -> CInt -> CInt

main :: IO ()
main = do
  len <- withCString "hello-ffi" c_strlen
  print (len, c_abs (-42), c_floor 3.9, callAbs p_abs (-99))
