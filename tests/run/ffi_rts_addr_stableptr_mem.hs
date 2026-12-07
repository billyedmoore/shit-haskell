{-# LANGUAGE MagicHash #-}

module Main where

import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.StablePtr (castStablePtrToPtr, freeStablePtr, newStablePtr)
import Foreign.Storable (peek, poke)
import GHC.Exts (Int (..), eqStablePtr#)
import GHC.Stable (StablePtr (..))

-- RTS global address imports (`&sym`, as used by GHC.Types.Unique.Supply and GHC.Conc.Sync).
foreign import ccall unsafe "&ghc_unique_inc"
  p_ghc_unique_inc :: Ptr Int

foreign import ccall unsafe "&ghc_unique_counter64"
  p_ghc_unique_counter64 :: Ptr Word64

foreign import ccall unsafe "&enabled_capabilities"
  p_enabled_capabilities :: Ptr CInt

foreign import ccall unsafe "string.h memset"
  c_memset :: Ptr Word8 -> CInt -> CSize -> IO (Ptr Word8)

foreign import ccall unsafe "string.h memcpy"
  c_memcpy :: Ptr Word8 -> Ptr Word8 -> CSize -> IO (Ptr Word8)

foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: Ptr Word8 -> Ptr Word8 -> CSize -> IO CInt

foreign import ccall unsafe "string.h memchr"
  c_memchr :: Ptr Word8 -> CInt -> CSize -> IO (Ptr Word8)

eqSP :: StablePtr a -> StablePtr a -> Bool
eqSP (StablePtr a) (StablePtr b) = case eqStablePtr# a b of
  0# -> False
  _  -> True

main :: IO ()
main = do
  -- RTS &sym address imports
  inc0 <- peek p_ghc_unique_inc
  cnt0 <- peek p_ghc_unique_counter64
  caps <- peek p_enabled_capabilities
  poke p_ghc_unique_inc (inc0 + 2)
  inc1 <- peek p_ghc_unique_inc
  poke p_ghc_unique_inc inc0
  print (inc0, cnt0, caps >= 1, inc1 - inc0)

  -- StablePtr equality and castStablePtrToPtr (T14624)
  sp1 <- newStablePtr (123 :: Int)
  sp2 <- newStablePtr (456 :: Int)
  print (eqSP sp1 sp1, eqSP sp1 sp2, castStablePtrToPtr sp1 == castStablePtrToPtr sp1, castStablePtrToPtr sp1 /= nullPtr)
  freeStablePtr sp1
  freeStablePtr sp2

  -- Float (32-bit) predicates vs Double (64-bit)
  let fltDenorm = 1.0e-40 :: Float
      fltNorm   = 1.0e-30 :: Float
      fltNaN    = (0.0 / 0.0) :: Float
      fltInf    = (1.0 / 0.0) :: Float
      fltNeg0   = (-0.0) :: Float
  print (isDenormalized fltDenorm, isDenormalized fltNorm, isNaN fltNaN, isInfinite fltInf, isNegativeZero fltNeg0)

  -- Raw malloc pointer memcpy / memset / memcmp / memchr
  p1 <- mallocBytes 8 :: IO (Ptr Word8)
  p2 <- mallocBytes 8 :: IO (Ptr Word8)
  _ <- c_memset p1 65 8
  poke (p1 `plusPtr` 5) (90 :: Word8)
  _ <- c_memcpy p2 p1 8
  cmp <- c_memcmp p1 p2 8
  found <- c_memchr p2 90 8
  foundVal <- peek found
  print (cmp, foundVal, found == p2 `plusPtr` 5)
  free p1
  free p2
