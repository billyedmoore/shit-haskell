{-# LANGUAGE TemplateHaskell #-}
module Main where
import THHelper

mul7 :: Int -> Int
mul7 = $$(typedMul 7)

main :: IO ()
main = print (mul7 6, $$(typedMul 10) 4)
