{-# LANGUAGE Safe #-}
module Main where

foreign import ccall "sin" c_sin :: Double -> Double

main :: IO ()
main = print (c_sin 0)
