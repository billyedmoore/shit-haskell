{-# LANGUAGE PatternSynonyms #-}
module Main where

pattern HeadOnly :: a -> [a]
pattern HeadOnly x <- (x:_)

bad :: [Int]
bad = HeadOnly 1

main :: IO ()
main = print bad
