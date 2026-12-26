module Main where

import Data.IORef
import Foreign.ForeignPtr
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr
import Foreign.Storable (peek, poke)
import System.Mem (performGC)
import System.Mem.StableName
import System.Mem.Weak

-- Covers StableName (identity, eqStableName, hashStableName across GC),
-- Weak (mkWeakPtr, deRefWeak, finalize firing once), ForeignPtr (malloc,
-- withForeignPtr, finalizeForeignPtr), and StablePtr roundtrip.

data Box = Box !Int

main :: IO ()
main = do
  -- 1. StableName identity & hash consistency across GC
  let b1 = Box 10
      b2 = Box 20
  sn1  <- makeStableName b1
  sn1b <- makeStableName b1
  sn2  <- makeStableName b2
  performGC
  sn1c <- makeStableName b1
  print (sn1 == sn1b, sn1 == sn2, sn1 == sn1c)
  print (eqStableName sn1 sn1b, eqStableName sn1 sn2)
  print (hashStableName sn1 == hashStableName sn1b, hashStableName sn1 == hashStableName sn1c)

  -- 2. Weak pointer + explicit finalizer running once
  finCount <- newIORef (0 :: Int)
  key <- newIORef "key-val"
  wk <- mkWeakPtr key (Just (modifyIORef' finCount (+ 1)))
  m1 <- deRefWeak wk
  print (case m1 of Just _ -> "alive"; Nothing -> "dead")
  finalize wk
  finalize wk
  m2 <- deRefWeak wk
  c  <- readIORef finCount
  print (case m2 of Just _ -> "alive"; Nothing -> "dead", c)

  -- 3. ForeignPtr allocation, read/write, and finalizeForeignPtr
  fp <- mallocForeignPtrBytes 8
  withForeignPtr fp $ \p -> do
    poke (p :: Ptr Int) 987654321
    v <- peek p
    print v
  finalizeForeignPtr fp

  -- 4. StablePtr roundtrip via Ptr
  sp <- newStablePtr ("stable-payload" :: String)
  let raw = castStablePtrToPtr sp
  print (raw /= nullPtr)
  let sp2 = castPtrToStablePtr raw :: StablePtr String
  val <- deRefStablePtr sp2
  putStrLn val
  freeStablePtr sp
