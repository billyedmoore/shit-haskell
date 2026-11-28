-- Deep stacks across many collections (the collector skips the deep frames it has made clean,
-- until a return reaches them): frames holding young objects made before a deep call and used
-- after it, exceptions thrown from deep down and caught half-way, nested runs
-- (unsafePerformIO), threads that switch while deep, and a thread killed while deep.
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

go :: Int -> Int
go 0 = 0
go n = let xs = [n, n + 1, n + 2] in case go (n - 1) of r -> r + sum xs `mod` 7

sumTo :: Int -> Integer
sumTo 0 = 0
sumTo n = fromIntegral n + sumTo (n - 1)

thrower :: Int -> Int -> IO Int
thrower k 0 = throwIO (ErrorCall ("bottom " ++ show k))
thrower k n
  | n == 5000 = do
      r <- try (thrower k (n - 1))
      case r of
        Left (ErrorCall m) -> return (length m + n)
        Right v -> return v
  | otherwise = do
      v <- thrower k (n - 1)
      let ys = replicate 3 n
      return $! v + sum ys `mod` 3

ref :: IORef Int
ref = unsafePerformIO (newIORef 0)
{-# NOINLINE ref #-}

nested :: Int -> Int
nested 0 = 0
nested n =
  let v = unsafePerformIO (modifyIORef' ref (+ 1) >> readIORef ref >>= \c -> return (c `mod` 5 + length (show [1 .. n `mod` 50])))
   in v `seq` (v + nested (n - 1))

yieldy :: Int -> IO Int
yieldy 0 = return 0
yieldy n = do
  when (n `mod` 10000 == 0) yield
  v <- yieldy (n - 1)
  return $! v + length [n `mod` 3 .. 2]

-- Deep, then blocked at the bottom until killed.
deepBlock :: MVar () -> MVar () -> Int -> IO Int
deepBlock reached never 0 = putMVar reached () >> takeMVar never >> return 0
deepBlock reached never n = do
  v <- deepBlock reached never (n - 1)
  return $! v + length (show n)

main :: IO ()
main = do
  print (go 300000)
  print (sumTo 200000)
  print (foldr (\x acc -> x + acc) 0 [1 .. 500000 :: Int])
  r <- try (evaluate (foldr (\x acc -> if x == 200000 then throw (ErrorCall "boom") else x + acc) 0 [1 .. 300000 :: Int]))
  print (r :: Either ErrorCall Int)
  forM_ [1 .. 3] $ \k -> thrower k 100000 >>= print
  print (nested 50000)
  mv <- newEmptyMVar
  forM_ [1 .. 4] $ \i -> forkIO (putMVar mv $! sumTo (30000 * i) + fromIntegral (go (20000 * i)))
  rs <- replicateM 4 (takeMVar mv)
  print (sum rs)
  done <- newEmptyMVar
  forM_ [1 .. 3] $ \i -> forkIO (yieldy (40000 * i) >>= putMVar done)
  xs <- replicateM 3 (takeMVar done)
  print (sum xs)
  reached <- newEmptyMVar
  never <- newEmptyMVar
  t <- forkIO (deepBlock reached never 100000 >>= print)
  takeMVar reached
  print (go 100000)
  killThread t
  print (go 200000)
