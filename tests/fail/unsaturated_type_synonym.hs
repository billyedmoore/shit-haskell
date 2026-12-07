module Main where

type Id a = a
data Box f = Box (f Int)

bad :: Box Id
bad = Box 1

main :: IO ()
main = pure ()
