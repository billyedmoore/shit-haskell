module Main where
import Data.Array.IO

main :: IO ()
main = do
  a <- newArray (0 :: Int, 3) "init" :: IO (IOArray Int String)
  writeArray a 1 "one"
  writeArray a 3 "three"
  print =<< getElems a
  u <- newArray (0 :: Int, 4) (0 :: Int) :: IO (IOUArray Int Int)
  mapM_ (\i -> writeArray u i (100 - i)) [0..4]
  print =<< getElems u
