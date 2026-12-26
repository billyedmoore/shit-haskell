module Main where
import Control.Monad.ST.Lazy
import Data.STRef.Lazy

-- Infinite stream produced lazily via Control.Monad.ST.Lazy!
countFrom :: Int -> [Int]
countFrom start = runST $ do
  r <- newSTRef start
  let go = do
        x <- readSTRef r
        writeSTRef r (x + 1)
        xs <- go
        pure (x : xs)
  go

main :: IO ()
main = do
  print (take 12 (countFrom 10))
  print (sum (take 100 (countFrom 1)))
