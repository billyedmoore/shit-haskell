module Main where
import Control.Monad.ST
import qualified Control.Monad.ST.Lazy as STL
import Data.STRef
import qualified Data.STRef.Lazy as STRL

strictSum :: Int -> Int
strictSum n = runST $ do
  acc <- newSTRef 0
  let go 0 = readSTRef acc
      go k = modifySTRef' acc (+ k) >> go (k - 1)
  go n

lazyStream :: [Int]
lazyStream = STL.runST $ do
  r <- STRL.newSTRef (0 :: Int)
  let go = do
        x <- STRL.readSTRef r
        STRL.writeSTRef r (x + 1)
        rest <- go
        pure (x : rest)
  go

main :: IO ()
main = do
  print (strictSum 100)
  print (take 10 lazyStream)
