{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types
import Foreign.Ptr

foreign import ccall "&abs" p_abs :: FunPtr (CInt -> CInt)
foreign import ccall "dynamic" callAbs :: FunPtr (CInt -> CInt) -> CInt -> CInt

main :: IO ()
main = print (p_abs /= nullFunPtr, callAbs p_abs (-123), callAbs p_abs 45)
