module Main where
import BaseD (Shared(..), bump)
import LeftB (fromLeft)
import RightC (fromRight)

main :: IO ()
main = do
  let s = bump (Shared 10)
  print (s, fromLeft s, fromRight s)
