{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types

-- Address imports ("&sym") must have type Ptr a or FunPtr a.
foreign import ccall "&labs" badAddr :: CInt

main :: IO ()
main = print badAddr
