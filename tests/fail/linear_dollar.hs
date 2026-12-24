{-# LANGUAGE LinearTypes #-}
module Main where

idL :: a %1 -> a
idL x = x

g :: a %1 -> a
g x = idL $ x

main :: IO ()
main = print (g (1 :: Int))
