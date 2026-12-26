{-# LANGUAGE LinearTypes #-}
module Main where
bad :: a %1 -> Int
bad _ = 0
main :: IO ()
main = print (bad (1 :: Int))
