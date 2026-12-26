module Main where
import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed (UArray, elems)

main :: IO ()
main = do
  let boxed :: [Int]
      boxed = runST $ do
        arr <- newArray (0 :: Int, 4) (1 :: Int) :: ST s (STArray s Int Int)
        mapM_ (\i -> do prev <- readArray arr (i - 1); writeArray arr i (prev * 2)) [1..4]
        getElems arr
      unboxed :: UArray Int Int
      unboxed = runSTUArray $ do
        arr <- newArray (0, 5) 0
        mapM_ (\i -> writeArray arr i (i * 3 + 1)) [0..5]
        pure arr
  print (boxed, elems unboxed)
