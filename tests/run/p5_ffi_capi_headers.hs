{-# LANGUAGE CApiFFI, ForeignFunctionInterface #-}
module Main (main) where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CDouble(..), CSize(..))

foreign import capi "math.h hypot"
  c_hypot :: CDouble -> CDouble -> CDouble

foreign import capi "string.h strnlen"
  c_strnlen :: CString -> CSize -> IO CSize

main :: IO ()
main = do
  print (c_hypot 3.0 4.0)
  n1 <- withCString "abcdefghij" (`c_strnlen` 5)
  n2 <- withCString "abc" (`c_strnlen` 10)
  print (n1, n2)
