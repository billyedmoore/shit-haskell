{-# LANGUAGE OrPatterns #-}
module Main where

-- GHC 9.12 OrPatterns forbids binding variables inside or-pattern alternatives.
badOr :: Either Int Int -> Int
badOr (Left x; Right x) = x

main :: IO ()
main = print (badOr (Left 1))
