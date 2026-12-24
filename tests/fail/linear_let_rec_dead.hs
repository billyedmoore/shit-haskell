{-# LANGUAGE LinearTypes #-}
module Main where

deadRec :: a %1 -> a
deadRec x = let xs = x : xs in x

main :: IO ()
main = print (deadRec (1 :: Int))
