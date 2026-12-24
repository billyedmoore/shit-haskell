{-# LANGUAGE Haskell2010, Safe, ForeignFunctionInterface #-}
module Main where

import Data.Int (Int64)

foreign import ccall "static wrapper" c_wrap :: Int64 -> IO Int64

main :: IO ()
main = c_wrap 1 >>= print
