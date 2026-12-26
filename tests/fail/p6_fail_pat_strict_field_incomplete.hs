module Main where
data S = S1 !Int | S2 !Bool
f :: S -> Int
f (S1 x) = x
main :: IO ()
main = print (f (S1 1))
