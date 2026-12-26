{-# LANGUAGE LinearTypes #-}
module Main where
bad :: a %1 -> Int
bad _ = 1
main :: IO ()
main = print (bad ())
