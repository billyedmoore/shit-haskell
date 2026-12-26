{-# LANGUAGE UnboxedSums #-}
module Main where
f :: (# Int | Bool #) -> Int
f (# x | #) = x
f (# 0 | #) = 1
f (# | _ #) = 2
main :: IO ()
main = print (f (# 3 | #))
