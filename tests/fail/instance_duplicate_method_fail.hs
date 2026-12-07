module Main where

data T = A | B

instance Eq T where
  A == A = True
  A /= A = False
  _ == _ = False

main :: IO ()
main = print (A == B)
