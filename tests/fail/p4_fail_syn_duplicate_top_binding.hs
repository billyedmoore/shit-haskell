module Main where

x :: Int
x = 1

y :: Int
y = 2

x = 3

main :: IO ()
main = print (x + y)
