{-# LANGUAGE LexicalNegation #-}
module Main where
bad :: Int
bad = 10 -2
main :: IO ()
main = print bad
