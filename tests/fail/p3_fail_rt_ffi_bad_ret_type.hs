{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

foreign import ccall "bar" c_bar :: IO [Int]

main :: IO ()
main = print =<< c_bar
