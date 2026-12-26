module Main (main) where

usedTop :: Int -> Int
usedTop n =
  let usedLocal = n * 2
      _ignoredLocal = n + 99
  in usedLocal + 1

_ignoredTop :: Int
_ignoredTop = 0

main :: IO ()
main = print (usedTop 20)
