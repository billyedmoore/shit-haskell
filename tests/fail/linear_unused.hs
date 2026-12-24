{-# LANGUAGE LinearTypes #-}
module Main where

f :: a %1 -> ()
f x = ()

main :: IO ()
main = print (f (1 :: Int))
