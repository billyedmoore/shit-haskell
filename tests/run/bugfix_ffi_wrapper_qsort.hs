{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Foreign.C.Types
import Foreign.Marshal.Array

type Cmp = Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall "wrapper" mkCmp :: Cmp -> IO (FunPtr Cmp)
foreign import ccall "stdlib.h qsort" c_qsort :: Ptr CInt -> CSize -> CSize -> FunPtr Cmp -> IO ()

cmpAsc :: Cmp
cmpAsc pa pb = do
  a <- peek pa
  b <- peek pb
  pure (if a < b then -1 else if a > b then 1 else 0)

cmpDesc :: Cmp
cmpDesc pa pb = negate <$> cmpAsc pa pb

main :: IO ()
main = do
  asc <- mkCmp cmpAsc
  desc <- mkCmp cmpDesc
  withArray [42, -5, 17, 0, 99, -100, 3, 17 :: CInt] $ \arr -> do
    c_qsort arr 8 (fromIntegral (sizeOf (0 :: CInt))) asc
    print =<< peekArray 8 arr
    c_qsort arr 8 (fromIntegral (sizeOf (0 :: CInt))) desc
    print =<< peekArray 8 arr
  freeHaskellFunPtr asc
  freeHaskellFunPtr desc
