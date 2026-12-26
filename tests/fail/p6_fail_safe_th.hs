{-# LANGUAGE Safe, TemplateHaskell #-}
module Main where
main :: IO ()
main = print $( [| 42 :: Int |] )
