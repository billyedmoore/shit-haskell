module Main where

bad :: String
bad = "hello\qworld"

main :: IO ()
main = putStrLn bad
