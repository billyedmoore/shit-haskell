module Main where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)

{-# NOINLINE cafCounter #-}
cafCounter :: IORef Int
cafCounter = unsafePerformIO (newIORef 0)

{-# NOINLINE sharedCAF #-}
sharedCAF :: [Int]
sharedCAF = unsafePerformIO $ do
  modifyIORef' cafCounter (+ 1)
  pure [10, 20, 30, 40, 50]

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  let a = sum sharedCAF
  performGC
  let b = sum (map (* 2) sharedCAF)
  performGC
  let f1 = fibs !! 30
      f2 = fibs !! 40
  performGC
  c <- (a + b) `seq` readIORef cafCounter
  print (a, b, c, f1, f2)
