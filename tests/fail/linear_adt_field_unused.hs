{-# LANGUAGE LinearTypes #-}
module Main where

data Pair a b = Pair a b

fstBad :: Pair a b %1 -> a
fstBad (Pair x y) = x

main :: IO ()
main = print (fstBad (Pair (1 :: Int) True))
