{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types

foreign import ccall "dynamic" callBad :: CInt -> IO CInt

main :: IO ()
main = pure ()
