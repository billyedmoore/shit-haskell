module Main where
import Data.IORef
import System.IO.Unsafe

{-# NOINLINE newCounter #-}
newCounter :: Int -> IORef Int
newCounter initVal = unsafePerformIO (newIORef initVal)

bump :: IORef Int -> IO Int
bump r = modifyIORef' r (+ 1) >> readIORef r

main :: IO ()
main = do
  let r1 = newCounter 0
      r2 = newCounter 100
  a <- bump r1
  b <- bump r1
  c <- bump r2
  print (a, b, c)
