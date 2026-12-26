{-# LANGUAGE LinearTypes #-}
module Main where
bad :: a %1 -> (a, a)
bad x = (x, x)
main :: IO ()
main = pure ()
