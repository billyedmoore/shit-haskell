module Main where
import System.Mem (performGC)

cafList :: [Int]
cafList = [1..5000]

cafSum :: Int
cafSum = sum cafList

useCaf :: Int -> Int
useCaf k = (cafList !! (k `mod` 5000)) + cafSum

main :: IO ()
main = do
  print (useCaf 123)
  performGC
  print (useCaf 4567)
  performGC
  print (length cafList)
