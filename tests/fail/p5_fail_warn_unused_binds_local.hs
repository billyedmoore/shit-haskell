module Main (main) where

main :: IO ()
main = do
  let deadLocal = 42 :: Int
  print (1 :: Int)
