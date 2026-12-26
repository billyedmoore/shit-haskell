{-# LANGUAGE NumDecimals #-}
module Main where

-- 1.5e0 is NOT integral, so it requires Fractional, not Num (Int).
badDec :: Int
badDec = 1.5e0

main :: IO ()
main = print badDec
