{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

foreign import ccall "wrapper" badWrap :: (Int -> Int) -> IO Int

main :: IO ()
main = pure ()
