{-# LANGUAGE LinearTypes #-}
module Main where
bad :: Int %1 -> Int
bad x = let %1 y = x in 0
main :: IO ()
main = print (bad 1)
