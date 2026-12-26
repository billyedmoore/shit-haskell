module Main where

evenAcc :: Int -> Int -> Int
evenAcc 0 acc = acc
evenAcc n acc = oddAcc (n - 1) (acc + n)

oddAcc :: Int -> Int -> Int
oddAcc 0 acc = acc * 2
oddAcc n acc = evenAcc (n - 1) (acc + n * 3)

main :: IO ()
main = print [evenAcc k 0 | k <- [0..25]]
