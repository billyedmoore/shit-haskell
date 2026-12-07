module BootLowerA (stepA) where
import BootLowerB (stepB)

stepA :: Int -> Int
stepA n = if n <= 0 then 0 else stepB (n - 1) + 1
