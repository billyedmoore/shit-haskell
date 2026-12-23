module Main where

data Color = Red | Green | Blue

pick :: Color -> Int
pick Red = 1
pick Green = 2

main :: IO ()
main = print (pick Red)
