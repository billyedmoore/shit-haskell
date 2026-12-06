module Main where

data Widget = Widget

bad :: String
bad = show Widget

main :: IO ()
main = putStrLn bad
