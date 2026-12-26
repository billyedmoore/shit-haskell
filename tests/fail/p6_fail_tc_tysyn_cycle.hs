module Main where
type A = B
type B = [A]
x :: A
x = []
main :: IO ()
main = pure ()
