{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Foreign.C.Types (CInt)

foreign import ccall "dynamic"
  badDynamic :: CInt -> IO CInt

main :: IO ()
main = print =<< badDynamic 1
