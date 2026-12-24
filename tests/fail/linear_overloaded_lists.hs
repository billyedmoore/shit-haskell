{-# LANGUAGE LinearTypes, OverloadedLists #-}
module Main where

bad :: a %1 -> [a]
bad x = [x]

main :: IO ()
main = print (bad (1 :: Int))
