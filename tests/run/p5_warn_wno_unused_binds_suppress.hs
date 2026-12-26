module Main (main) where

deadTop :: Int
deadTop = 999

helper :: Int -> Int
helper x =
  let deadLocal = x * 10
  in x + 1

main :: IO ()
main = print (helper 41)
