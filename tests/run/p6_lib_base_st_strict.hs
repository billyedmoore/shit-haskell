module Main where
import Control.Monad
import Control.Monad.ST.Strict
import Data.STRef

fibST :: Int -> Int
fibST n = runST $ do
  a <- newSTRef 0
  b <- newSTRef 1
  replicateM_ n $ do
    x <- readSTRef a
    y <- readSTRef b
    writeSTRef a y
    modifySTRef' b (+ x)
  readSTRef a

main :: IO ()
main = do
  print [fibST k | k <- [0..15]]
  v <- stToIO $ do
    r <- newSTRef (10 :: Int)
    modifySTRef' r (* 4)
    modifySTRef' r (+ 2)
    readSTRef r
  print v
