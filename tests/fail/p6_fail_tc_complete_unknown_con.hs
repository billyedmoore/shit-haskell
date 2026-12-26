module Main where
data Color = Red | Green
{-# COMPLETE Red, Green, NonExistent #-}
main :: IO ()
main = pure ()
