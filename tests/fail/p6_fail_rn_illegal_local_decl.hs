module Main where
f :: Int
f = let data T = T in 1
main :: IO ()
main = print f
