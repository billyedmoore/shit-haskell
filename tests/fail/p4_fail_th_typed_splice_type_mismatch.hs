{-# LANGUAGE TemplateHaskell #-}
module Main where

bad :: Int
bad = $$([|| True ||])

main :: IO ()
main = print bad
