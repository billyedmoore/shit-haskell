module Main where

import Control.Monad (forM_)
import Control.Monad.ST
import Data.Ratio
import Data.STRef

stFib :: Int -> Int
stFib n = runST $ do
  a <- newSTRef 0
  b <- newSTRef 1
  forM_ [1..n] $ \_ -> do
    x <- readSTRef a
    y <- readSTRef b
    writeSTRef a y
    modifySTRef' b (+ x)
  readSTRef a

main :: IO ()
main = do
  let r1 = (2 % 6) + (1 % 3)
      r2 = (7 % 4) * (8 % 21)
      r3 = approxRational (3.14159265 :: Double) 0.001
  print (numerator r1, denominator r1, r2, r3, stFib 15)
