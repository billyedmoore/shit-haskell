{-# LANGUAGE NoTransformListComp #-}
module Main where
xs :: [Int]
xs = [x | x <- [1..3], then reverse]
main :: IO ()
main = print xs
