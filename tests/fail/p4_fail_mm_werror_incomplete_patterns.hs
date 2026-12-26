module Main where

data Color = R | G | B

partial :: Color -> Int
partial R = 1
partial G = 2

main :: IO ()
main = print (partial R)
