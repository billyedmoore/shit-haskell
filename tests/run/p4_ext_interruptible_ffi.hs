{-# LANGUAGE ForeignFunctionInterface, InterruptibleFFI #-}
module Main where
import Foreign.C.Types

foreign import ccall interruptible "abs" c_abs :: CInt -> IO CInt

main :: IO ()
main = c_abs (-42) >>= print
