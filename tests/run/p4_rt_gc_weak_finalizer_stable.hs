module Main where

import Data.IORef
import Foreign.StablePtr
import System.Mem (performGC)
import System.Mem.StableName
import System.Mem.Weak

main :: IO ()
main = do
  -- StablePtr round-trip across GC
  sp <- newStablePtr ([1, 2, 3, 4, 5] :: [Int])
  performGC
  xs <- deRefStablePtr sp
  freeStablePtr sp

  -- StableName equality
  let pair = (10 :: Int, 20 :: Int)
  sn1 <- makeStableName pair
  sn2 <- makeStableName pair
  let snEq = sn1 == sn2

  -- Weak pointer + explicit finalizer (keep key live across performGC)
  finRan <- newIORef False
  key <- newIORef (42 :: Int)
  wk <- mkWeakPtr key (Just (writeIORef finRan True))
  performGC
  before <- deRefWeak wk
  beforeVal <- maybe (pure (-1)) readIORef before
  keyAlive <- readIORef key
  finalize wk
  after <- deRefWeak wk
  ran <- readIORef finRan
  print (xs, snEq, beforeVal, keyAlive, maybe True (const False) after, ran)
