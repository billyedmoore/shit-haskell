{-# LANGUAGE NoParallelListComp #-}
module Main where
xs :: [Int]
xs = [x + y | x <- [1,2] | y <- [3,4]]
main :: IO ()
main = print xs
