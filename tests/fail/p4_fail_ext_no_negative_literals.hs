{-# LANGUAGE NoNegativeLiterals #-}
module Main where
-- Without NegativeLiterals or LexicalNegation, f -1 parses as (f - 1)
f :: Int -> Int
f x = x
main :: IO ()
main = print (f -1)
