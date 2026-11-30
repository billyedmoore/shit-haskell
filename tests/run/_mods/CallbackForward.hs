module CallbackForward (forward) where

{-# NOINLINE forward #-}
forward :: ((Int -> Int) -> Int -> Int -> Int) -> (Int -> Int) -> Int -> Int -> Int
forward walk callback n x = walk callback n x
