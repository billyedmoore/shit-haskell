{-# LANGUAGE CPP #-}
-- Regression for kdl-hs / hooky: single-quoted '/*' and '*/' inside a Haskell
-- line comment must not open a C block comment during CPP preprocessing.
module Main where

-- multi-line-comment := '/*' commented-block
-- commented-block :=
--     '*/' | (multi-line-comment | '*' | '/' | [^*/]+) commented-block
keptValue :: Int
keptValue = 42

-- Primes and escaped char literals before a real C comment still work.
x' :: Int
x' = 10

slash :: Char
slash = '/'

quote :: Char
quote = '\'' /* real C comment stripped by CPP */

main :: IO ()
main = print (keptValue, x', slash, quote)
