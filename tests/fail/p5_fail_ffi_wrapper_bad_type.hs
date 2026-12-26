{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Foreign.C.Types (CInt)
import Foreign.Ptr (FunPtr)

foreign import ccall "wrapper"
  badWrapper :: (CInt -> IO CInt) -> FunPtr (CInt -> IO CInt)

main :: IO ()
main = pure ()
