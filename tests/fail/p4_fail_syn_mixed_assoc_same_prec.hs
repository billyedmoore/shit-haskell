module Main where

infixl 6 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a + b

infixr 6 <:>
(<:>) :: Int -> Int -> Int
a <:> b = a * b

bad :: Int
bad = 1 <+> 2 <:> 3

main :: IO ()
main = print bad
