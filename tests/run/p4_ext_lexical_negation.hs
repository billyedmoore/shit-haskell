{-# LANGUAGE LexicalNegation #-}
module Main where

add :: Int -> Int -> Int
add a b = a + b

main :: IO ()
main = print (add -3 10, 10 - 3 :: Int)
