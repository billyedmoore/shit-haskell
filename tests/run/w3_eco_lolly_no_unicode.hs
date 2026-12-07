module Main where

-- Without UnicodeSyntax, ⊸ is an ordinary symbolic operator, not a linear arrow.
(⊸) :: Int -> Int -> Int
x ⊸ y = x * 10 + y

main :: IO ()
main = print (4 ⊸ 2)
