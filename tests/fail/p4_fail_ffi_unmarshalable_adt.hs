{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

data Custom = Custom Int

foreign import ccall "abs" badArg :: Custom -> IO Int

main :: IO ()
main = print =<< badArg (Custom 1)
