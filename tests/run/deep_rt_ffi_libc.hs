{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CDouble (..), CInt (..), CLong (..), CSize (..))

foreign import ccall unsafe "abs" c_abs :: CInt -> CInt
foreign import ccall safe "labs" c_labs :: CLong -> CLong
foreign import ccall unsafe "strlen" c_strlen :: CString -> IO CSize
foreign import ccall safe "memcmp" c_memcmp :: CString -> CString -> CSize -> IO CInt
foreign import ccall unsafe "floor" c_floor :: CDouble -> CDouble
foreign import ccall safe "ceil" c_ceil :: CDouble -> CDouble
foreign import ccall unsafe "sqrt" c_sqrt :: CDouble -> CDouble

main :: IO ()
main = do
  print (c_abs (-123), c_abs 0, c_abs 45)
  print (c_labs (-987654321), c_labs 42)
  len1 <- withCString "haskell-ffi" c_strlen
  len2 <- withCString "" c_strlen
  print (len1, len2)
  cmpEq <- withCString "abcdef" $ \p1 ->
    withCString "abcdef" $ \p2 -> signum <$> c_memcmp p1 p2 6
  cmpLt <- withCString "abcXef" $ \p1 ->
    withCString "abcYef" $ \p2 -> signum <$> c_memcmp p1 p2 6
  cmpGt <- withCString "zbc" $ \p1 ->
    withCString "abc" $ \p2 -> signum <$> c_memcmp p1 p2 3
  print (cmpEq, cmpLt, cmpGt)
  print (c_floor 3.75, c_floor (-3.25), c_ceil 3.25, c_ceil (-3.75))
  print (c_sqrt 16.0, c_sqrt 6.25, c_sqrt 0.0)
