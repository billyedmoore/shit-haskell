{-# LANGUAGE LinearTypes #-}
module Main where

data Pair a = Pair { p1 :: a, p2 :: a }

bad :: a %1 -> Pair a
bad x = Pair { p1 = x, p2 = x }

main :: IO ()
main = pure ()
