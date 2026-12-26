{-# LANGUAGE ForeignFunctionInterface, InterruptibleFFI #-}
module Main (main) where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc (mallocBytes, finalizerFree)
import Foreign.Marshal.Array (withArray, peekArray)
import Foreign.Ptr (Ptr, FunPtr, freeHaskellFunPtr, castPtr, plusPtr)
import Foreign.StablePtr
import Foreign.Storable (peek, poke, sizeOf)

foreign import ccall unsafe "abs"
  c_abs_unsafe :: CInt -> CInt

foreign import ccall safe "strlen"
  c_strlen_safe :: CString -> IO CSize

foreign import ccall interruptible "strlen"
  c_strlen_intr :: CString -> IO CSize

type CmpFn = Ptr CInt -> Ptr CInt -> IO CInt

foreign import ccall safe "qsort"
  c_qsort :: Ptr CInt -> CSize -> CSize -> FunPtr CmpFn -> IO ()

foreign import ccall "wrapper"
  mkCmp :: CmpFn -> IO (FunPtr CmpFn)

foreign import ccall "dynamic"
  callCmp :: FunPtr CmpFn -> CmpFn

main :: IO ()
main = do
  print (c_abs_unsafe (-42), c_abs_unsafe 17)
  l1 <- withCString "haskell-ffi" c_strlen_safe
  l2 <- withCString "interruptible" c_strlen_intr
  print (l1, l2)

  -- wrapper + dynamic + C qsort callback (descending order)
  let descCmp :: CmpFn
      descCmp pa pb = do
        a <- peek pa
        b <- peek pb
        pure (if a > b then (-1) else if a < b then 1 else 0)
  cmpPtr <- mkCmp descCmp
  -- Invoke via dynamic FunPtr call
  dynRes <- withArray [10, 20] $ \p -> callCmp cmpPtr p (castPtr p)
  -- Invoke via C qsort
  sorted <- withArray ([5, 1, 9, 3, 7, 2, 8, 4, 6] :: [CInt]) $ \arr -> do
    c_qsort arr 9 (fromIntegral (sizeOf (0 :: CInt))) cmpPtr
    peekArray 9 arr
  freeHaskellFunPtr cmpPtr
  print (dynRes, sorted)

  -- ForeignPtr: mallocForeignPtr, plusForeignPtr, castForeignPtr, newForeignPtr finalizerFree
  fp1 <- mallocForeignPtrBytes 16
  withForeignPtr fp1 $ \p -> do
    poke (castPtr p :: Ptr CInt) 11
    poke (castPtr p `plusPtr_local` 4) (22 :: CInt)
  let fp2 = plusForeignPtr fp1 4
  v1 <- withForeignPtr (castForeignPtr fp1 :: ForeignPtr CInt) peek
  v2 <- withForeignPtr (castForeignPtr fp2 :: ForeignPtr CInt) peek
  raw <- mallocBytes 8 :: IO (Ptr CInt)
  poke raw 333
  fp3 <- newForeignPtr finalizerFree raw
  v3 <- withForeignPtr fp3 peek
  print (v1, v2, v3)

  -- StablePtr cast round-trip
  sp <- newStablePtr ("stable-ffi", 987 :: Int)
  let pSp = castStablePtrToPtr sp
      sp' = castPtrToStablePtr pSp :: StablePtr (String, Int)
  val <- deRefStablePtr sp'
  freeStablePtr sp'
  print val

plusPtr_local :: Ptr a -> Int -> Ptr CInt
plusPtr_local p n = castPtr (plusPtr p n)
