{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

data Custom = Custom Int

foreign import ccall "foo" c_foo :: Custom -> IO ()

main :: IO ()
main = c_foo (Custom 1)
