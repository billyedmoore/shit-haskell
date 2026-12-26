module Main where

import Text.Printf

main :: IO ()
main = do
  let s1 = printf "%d + %04d = %x" (7 :: Int) (42 :: Int) (255 :: Int) :: String
      s2 = printf "%-6s|%.2f|%c|%%" "hi" (3.14159 :: Double) 'Z' :: String
  putStrLn s1
  putStrLn s2
