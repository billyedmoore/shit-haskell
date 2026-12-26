module Main where

f :: (Show a, Read a) => String -> String
f s = show (read s)

main :: IO ()
main = putStrLn (f "1")
