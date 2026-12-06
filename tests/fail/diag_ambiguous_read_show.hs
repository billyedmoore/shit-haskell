module Main where

bad :: String
bad = show (read "1")

main :: IO ()
main = putStrLn bad
