{-# LANGUAGE UnboxedTuples #-}
module Main where
f :: (# Int, Bool #) -> Int
f (# x, _ #) = x
f (# 0, True #) = 1
main :: IO ()
main = print (f (# 2, True #))
