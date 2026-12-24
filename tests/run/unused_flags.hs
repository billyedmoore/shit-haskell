{-# OPTIONS_GHC -Wno-unused-matches #-}
import Data.List (sort)

deadTop :: Int
deadTop = 1

useLocal :: Int -> Int
useLocal unusedArg =
  let deadLocal = 2 :: Int
  in 3

main :: IO ()
main = print (useLocal 0)
