{-# LANGUAGE Safe, TemplateHaskell #-}
module Main where

-- Illegal: TemplateHaskell is ignored in Safe mode, so a TH splice must fail.
val :: Int
val = $([| 1 :: Int |])

main :: IO ()
main = print val
