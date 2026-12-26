module Main where
import Data.IORef

main :: IO ()
main = do
  r1 <- newIORef (0 :: Int)
  r2 <- newIORef (0 :: Int)
  writeIORef r1 10
  writeIORef r2 20
  a <- readIORef r1
  writeIORef r1 30
  b <- readIORef r1
  c <- readIORef r2
  print (a, b, c)
