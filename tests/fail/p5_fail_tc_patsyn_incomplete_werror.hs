{-# LANGUAGE PatternSynonyms #-}
module Main where

pattern Zero :: Int
pattern Zero = 0

pattern One :: Int
pattern One = 1

f :: Int -> Int
f Zero = 10
f One  = 20

main :: IO ()
main = print (f 0)
