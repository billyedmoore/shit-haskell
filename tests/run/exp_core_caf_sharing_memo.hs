module Main where
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

{-# NOINLINE sharedCaf #-}
sharedCaf :: Int
sharedCaf = unsafePerformIO (modifyIORef' counter (+ 1) >> pure 777)

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  let a = sharedCaf
      b = sharedCaf
      c = sharedCaf
  print (a, b, c)
  print =<< readIORef counter
  print (take 15 fibs)
