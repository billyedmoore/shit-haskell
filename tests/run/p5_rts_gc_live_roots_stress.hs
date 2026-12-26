{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Monad (replicateM_, forM_)
import Data.IORef
import Foreign.Ptr (Ptr(..))
import Foreign.StablePtr
import Foreign.Storable (peek, poke)
import GHC.Exts
import GHC.IO (IO(..))
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)
import System.Mem.StableName (makeStableName)
import System.Mem.Weak (mkWeakPtr, deRefWeak)

{-# NOINLINE cafRef #-}
cafRef :: IORef [Int]
cafRef = unsafePerformIO (newIORef [10, 20, 30])

-- Use standard IORef in a CAF via TVar/MVar/IORef passed from main + lazy CAF thunk
{-# NOINLINE cafLazy #-}
cafLazy :: [Int]
cafLazy = [i * i | i <- [1..20]]

churn :: Int -> IO Int
churn n = pure $! sum [1..n]

data ArrBox a = ArrBox (MutableArray# RealWorld a)
data ByteArrBox = ByteArrBox (MutableByteArray# RealWorld)

main :: IO ()
main = do
  -- IORef
  ref <- newIORef (100 :: Int)
  -- MVar
  mv <- newMVar ("hello" :: String)
  -- TVar
  tv <- newTVarIO ([1, 2, 3] :: [Int])
  -- MutableArray#
  ArrBox marr <- IO $ \s -> case newArray# 8# ("init" :: String) s of
    (# s1, a #) -> (# s1, ArrBox a #)
  forM_ [0..7] $ \(I# i) ->
    IO $ \s -> (# writeArray# marr i ("slot-" ++ show (I# i)) s, () #)
  -- Pinned MutableByteArray# accessed via raw Addr# across GC
  ByteArrBox pba <- IO $ \s -> case newPinnedByteArray# 64# s of
    (# s1, ba #) -> (# s1, ByteArrBox ba #)
  let rawPtr = Ptr (mutableByteArrayContents# pba) :: Ptr Int
  poke rawPtr 0x123456789ABCDEF

  -- StablePtr & StableName
  let payload = ("stable-payload", [1..10 :: Int])
  sp <- newStablePtr payload
  sn1 <- makeStableName payload

  -- Weak pointer whose key stays live
  liveKey <- newIORef (777 :: Int)
  wkLive <- mkWeakPtr liveKey Nothing

  -- Run 12 GC cycles with garbage churn in between
  replicateM_ 12 $ do
    _ <- churn 5000
    modifyIORef' ref (+ 1)
    modifyIORef' cafRef (map (+ 1))
    atomically $ modifyTVar' tv (map (+ 1))
    performGC

  -- Verify all roots survived intact
  rVal <- readIORef ref
  cVal <- readIORef cafRef
  mVal <- readMVar mv
  tVal <- readTVarIO tv
  arrVals <- mapM (\(I# i) -> IO $ \s -> readArray# marr i s) [0..7]
  pbaVal <- peek rawPtr
  spVal <- deRefStablePtr sp
  sn2 <- makeStableName payload
  wkRes <- deRefWeak wkLive
  wkVal <- maybe (pure (-1)) readIORef wkRes

  -- Keep pba and liveKey alive until after verification
  _ <- IO $ \s -> (# touch# pba s, () #)
  _ <- readIORef liveKey
  freeStablePtr sp

  print rVal
  print cVal
  print mVal
  print tVal
  print arrVals
  print pbaVal
  print spVal
  print (sn1 == sn2)
  print wkVal
  print (sum cafLazy)
