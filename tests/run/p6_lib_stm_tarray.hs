module Main where
import Control.Concurrent.STM
import Data.Array.MArray

main :: IO ()
main = do
  res <- atomically $ do
    arr <- newArray (0 :: Int, 4) (0 :: Int) :: STM (TArray Int Int)
    mapM_ (\i -> writeArray arr i (i * i)) [0..4]
    xs <- getElems arr
    b <- getBounds arr
    pure (b, xs)
  print res
