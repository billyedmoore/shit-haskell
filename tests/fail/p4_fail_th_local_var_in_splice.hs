{-# LANGUAGE TemplateHaskell #-}
module Main where

bad :: Int -> Int
bad x = $(if x > 0 then [| 1 |] else [| 2 |])

main :: IO ()
main = print (bad 1)
