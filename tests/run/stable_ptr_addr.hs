{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, minusPtr, nullPtr)
import Foreign.StablePtr
import Foreign.Storable (peek, poke)
import GHC.Exts
import GHC.IO (IO (..))
import GHC.Stable (StablePtr (..))
import System.Mem (performGC)

main :: IO ()
main = do
  -- 1. Basic StablePtr round-trip + non-null pointer + GC survival
  sp1 <- newStablePtr ("hello" :: String)
  sp2 <- newStablePtr ("world" :: String)
  let p1 = castStablePtrToPtr sp1
      p2 = castStablePtrToPtr sp2
  print (p1 /= nullPtr)
  print (p2 /= nullPtr)
  print (p1 /= p2)
  print (p1 `minusPtr` p1)
  print (nullPtr `minusPtr` nullPtr)

  -- 2. Storable poke/peek of StablePtr through memory (Addr# representation)
  alloca $ \(buf :: Ptr (StablePtr String)) -> do
    poke buf sp1
    sp1' <- peek buf
    print (castStablePtrToPtr sp1' == p1)
    performGC
    v1 <- deRefStablePtr sp1'
    putStrLn v1

  -- 3. ByteArray# unaligned StablePtr read/write/index
  ok <- IO $ \s0 ->
    case newByteArray# 16# s0 of
      (# s1, mba #) ->
        case sp1 of
          StablePtr raw1 ->
            case writeWord8ArrayAsStablePtr# mba 3# raw1 s1 of
              s2 ->
                case readWord8ArrayAsStablePtr# mba 3# s2 of
                  (# s3, raw1' #) ->
                    case eqStablePtr# raw1 raw1' of
                      eq1 ->
                        case sp2 of
                          StablePtr raw2 ->
                            case eqStablePtr# raw1 raw2 of
                              eq2 -> (# s3, (I# eq1, I# eq2) #)
  print ok

  -- 4. deRefStablePtr must be lazy (must not force an error thunk)
  spLazy <- newStablePtr (error "must not be forced" :: Int)
  _ <- deRefStablePtr spLazy
  putStrLn "lazy ok"

  freeStablePtr sp1
  freeStablePtr sp2
  freeStablePtr spLazy
