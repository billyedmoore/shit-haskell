{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign
import Foreign.C.String

main :: IO ()
main = do
  s1 <- withCString "hello\x00ignored" peekCString
  (s2, n2) <- withCStringLen "abc\0def" $ \(p, l) -> do
    s <- peekCStringLen (p, l)
    pure (s, l)
  cs <- newCString "heap-cstr"
  s3 <- peekCString cs
  free cs

  copied <- withArray [10, 20, 30, 40 :: Int32] $ \src ->
    allocaArray 4 $ \dst -> do
      copyArray dst src 4
      peekArray 4 dst

  val <- alloca $ \p -> do
    poke p (123456 :: Int64)
    peek p

  print (s1, s2, n2, s3, copied, val)
