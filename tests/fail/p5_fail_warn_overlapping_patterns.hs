module Main (main) where

f :: Maybe Int -> Int
f Nothing = 0
f _       = 1
f (Just x) = x

main :: IO ()
main = print (f (Just 3))
