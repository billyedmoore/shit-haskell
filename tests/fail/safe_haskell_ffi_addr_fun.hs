{-# LANGUAGE Haskell2010, Safe, ForeignFunctionInterface #-}
module Main where

import Foreign.Ptr (Ptr)

foreign import ccall "&foo" badAddr :: Int -> Ptr Int

main :: IO ()
main = pure ()
