module BootLowerB (stepB) where
import {-# source #-} BootLowerA (stepA)

stepB :: Int -> Int
stepB n = if n <= 0 then 0 else stepA (n - 1) + 10
