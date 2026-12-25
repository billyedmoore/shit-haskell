module Main where

import Data.Int (Int32)
import Data.Word (Word8)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtr, mallocForeignPtrArray, plusForeignPtr, touchForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes, free, malloc)
import Foreign.Marshal.Array (advancePtr, copyArray, moveArray, peekArray, pokeArray, withArray, withArrayLen)
import Foreign.Marshal.Utils (copyBytes, fillBytes, fromBool, toBool, with)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (Storable (..))

data Point = Point Int32 Int32 Double deriving (Eq, Show)

instance Storable Point where
  sizeOf _ = 16
  alignment _ = 8
  peek p = do
    x <- peekByteOff p 0
    y <- peekByteOff p 4
    z <- peekByteOff p 8
    pure (Point x y z)
  poke p (Point x y z) = do
    pokeByteOff p 0 x
    pokeByteOff p 4 y
    pokeByteOff p 8 z

main :: IO ()
main = do
  -- Custom Storable + alloca / with / malloc / free
  p1 <- alloca $ \ptr -> do
    poke ptr (Point 10 (-20) 3.5)
    peek ptr
  print p1

  p2 <- with (Point 1 2 4.25) peek
  print p2

  raw <- malloc :: IO (Ptr Point)
  poke raw (Point 7 8 9.5)
  p3 <- peek raw
  free raw
  print p3

  -- Marshal.Array + copyArray / moveArray / advancePtr
  arrRes <- withArrayLen [10, 20, 30, 40, 50 :: Int32] $ \n ptr -> do
    a <- peekArray n ptr
    allocaBytes (n * sizeOf (0 :: Int32)) $ \dst -> do
      copyArray dst ptr n
      moveArray (advancePtr dst 1) dst (n - 1)
      b <- peekArray n dst
      pokeArray dst [1, 2, 3, 4, 5]
      c <- peekArray n dst
      pure (a, b, c)
  print arrRes

  -- Marshal.Utils fillBytes / copyBytes / fromBool / toBool
  bytesRes <- allocaBytes 6 $ \buf -> do
    fillBytes buf (0x41 :: Word8) 6
    withArray ([0x58, 0x59 :: Word8]) $ \src ->
      copyBytes (buf `plusPtr` 2) src 2
    peekArray 6 (castPtr buf :: Ptr Word8)
  print (bytesRes, fromBool True :: Int32, fromBool False :: Int32, toBool (1 :: Int32), toBool (0 :: Int32))

  -- StablePtr round-trip via castStablePtrToPtr / castPtrToStablePtr
  sp <- newStablePtr ("stable-payload", [1, 2, 3 :: Int])
  let rawP = castStablePtrToPtr sp
      sp'  = castPtrToStablePtr rawP
  val <- deRefStablePtr sp' :: IO (String, [Int])
  freeStablePtr sp
  print val

  -- ForeignPtr mallocForeignPtr / mallocForeignPtrArray / plusForeignPtr / touchForeignPtr
  fp <- mallocForeignPtr :: IO (ForeignPtr Point)
  withForeignPtr fp $ \ptr -> poke ptr (Point (-1) 42 0.125)
  fpVal <- withForeignPtr fp peek
  touchForeignPtr fp
  print fpVal

  farr <- mallocForeignPtrArray 4 :: IO (ForeignPtr Int32)
  withForeignPtr farr $ \ptr -> pokeArray ptr [100, 200, 300, 400]
  let farr2 = plusForeignPtr farr (2 * sizeOf (0 :: Int32)) :: ForeignPtr Int32
  tailVals <- withForeignPtr farr2 (peekArray 2)
  print tailVals
