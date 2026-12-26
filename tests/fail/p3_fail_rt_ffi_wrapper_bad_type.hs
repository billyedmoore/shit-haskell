{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types

foreign import ccall "wrapper" mkBad :: (CInt -> IO CInt) -> IO CInt

main :: IO ()
main = pure ()
