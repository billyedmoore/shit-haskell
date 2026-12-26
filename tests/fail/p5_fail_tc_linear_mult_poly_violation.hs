{-# LANGUAGE LinearTypes #-}
module Main where

bad :: a %m -> (a, a)
bad x = (x, x)

main :: IO ()
main = print (bad (1 :: Int))
