module Main (main) where

f :: Int -> Int
f unusedArg =
  let unusedLoc = 10 :: Int
  in 42

main :: IO ()
main = print (f 1)
