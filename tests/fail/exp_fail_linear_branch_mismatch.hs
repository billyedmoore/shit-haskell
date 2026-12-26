{-# LANGUAGE LinearTypes #-}
module Main where
bad :: Bool -> Int %1 -> Int
bad True x = x
bad False _ = 0
main :: IO ()
main = print (bad True 1)
