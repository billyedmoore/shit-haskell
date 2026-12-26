{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign
import Foreign.C.Types

type BinOp = CInt -> CInt -> IO CInt
foreign import ccall "wrapper" mkBinOp :: BinOp -> IO (FunPtr BinOp)
foreign import ccall "dynamic" callBinOp :: FunPtr BinOp -> BinOp

type CmpFn = Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall "wrapper" mkCmp :: CmpFn -> IO (FunPtr CmpFn)
foreign import ccall safe "qsort" c_qsort :: Ptr CInt -> CSize -> CSize -> FunPtr CmpFn -> IO ()

main :: IO ()
main = do
  let offset = 100 :: CInt
  fp <- mkBinOp (\x y -> pure (x * 10 + y + offset))
  r1 <- callBinOp fp 3 7
  freeHaskellFunPtr fp

  cmp <- mkCmp $ \p1 p2 -> do
    a <- peek p1
    b <- peek p2
    pure (if a < b then -1 else if a > b then 1 else 0)
  sorted <- withArray [9, 2, 7, 1, 5, 3 :: CInt] $ \arr -> do
    c_qsort arr 6 (fromIntegral (sizeOf (0 :: CInt))) cmp
    peekArray 6 arr
  freeHaskellFunPtr cmp
  print (r1, sorted)
