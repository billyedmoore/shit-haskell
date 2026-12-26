{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types

hsMulAdd :: CInt -> CInt -> CInt
hsMulAdd x y = x * y + 7

hsIOBump :: CInt -> IO CInt
hsIOBump n = pure (n * 3 - 1)

foreign export ccall "p4_hs_mul_add" hsMulAdd :: CInt -> CInt -> CInt
foreign export ccall "p4_hs_io_bump" hsIOBump :: CInt -> IO CInt

foreign import ccall safe "p4_hs_mul_add" c_hsMulAdd :: CInt -> CInt -> IO CInt
foreign import ccall safe "p4_hs_io_bump" c_hsIOBump :: CInt -> IO CInt

main :: IO ()
main = do
  a <- c_hsMulAdd 6 7
  b <- c_hsIOBump 15
  print (a, b)
