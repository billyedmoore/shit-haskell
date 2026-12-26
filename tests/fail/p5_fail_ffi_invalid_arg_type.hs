{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

foreign import ccall "abs"
  badAbs :: String -> Int

main :: IO ()
main = print (badAbs "123")
