module Main (main) where

data Tri = T1 | T2 | T3

fromTri :: Tri -> Int
fromTri T1 = 1
fromTri T2 = 2

main :: IO ()
main = print (fromTri T1)
