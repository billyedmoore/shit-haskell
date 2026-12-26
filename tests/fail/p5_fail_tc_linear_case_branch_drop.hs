{-# LANGUAGE LinearTypes #-}
module Main where

bad :: Bool -> a %1 -> Maybe a
bad True  x = Just x
bad False _ = Nothing

main :: IO ()
main = print (bad True (1 :: Int))
