module Main where

infixl 6 <+>
infixr 7 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a + b

main :: IO ()
main = print (1 <+> 2)
