module Main where
data Color = Red | Green
helper :: Color -> Int
helper _ = 0
{-# COMPLETE Red, helper :: Color #-}
main :: IO ()
main = pure ()
