{-# LANGUAGE LexicalNegation #-}
module Main where

-- Under LexicalNegation, `(- 5)` parses as a right section of `(-)` (type `Num a => a -> a`),
-- not as the negated literal `-5 :: Int`.
badVal :: Int
badVal = (- 5)

main :: IO ()
main = print badVal
