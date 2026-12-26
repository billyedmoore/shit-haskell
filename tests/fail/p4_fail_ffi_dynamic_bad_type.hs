{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

foreign import ccall "dynamic" badDyn :: Int -> Int -> IO Int

main :: IO ()
main = pure ()
