{-# LANGUAGE LinearTypes #-}
module Main where

idM :: a -> a
idM x = x

g :: a %1 -> a
g x = idM x

main :: IO ()
main = print (g (1 :: Int))
