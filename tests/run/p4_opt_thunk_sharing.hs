module Main where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE tick #-}
tick :: IORef Int -> Int -> Int
tick ref v = unsafePerformIO $ do
  modifyIORef' ref (+ 1)
  pure v

{-# NOINLINE useTwice #-}
useTwice :: Int -> (Int, Int)
useTwice x = (x + 1, x + 2)

{-# NOINLINE mapShared #-}
mapShared :: (Int -> Int) -> [Int] -> [Int]
mapShared f = map f

main :: IO ()
main = do
  r1 <- newIORef 0
  let shared1 = tick r1 10
      p1 = useTwice shared1
      p2 = (shared1, shared1 + shared1)
  c1 <- p1 `seq` p2 `seq` readIORef r1

  r2 <- newIORef 0
  let shared2 = tick r2 5
      ys = mapShared (\k -> shared2 + k) [1, 2, 3, 4]
  let s2 = sum ys
  c2 <- s2 `seq` readIORef r2

  -- Unused let-bound thunk must not be forced at all.
  r3 <- newIORef 0
  let unused = tick r3 99
      kept = const (42 :: Int) unused
  c3 <- kept `seq` readIORef r3

  print (p1, p2, c1, s2, c2, kept, c3)
