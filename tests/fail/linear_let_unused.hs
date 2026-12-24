{-# LANGUAGE LinearTypes #-}
module Main where

f :: ()
f = let %1 y = (1 :: Int) in ()

main :: IO ()
main = print f
