{-# LANGUAGE TemplateHaskell #-}
module Main where

-- Illegal: typed TH splice returns Code Q String where Int is expected.
bad :: Int
bad = $$([|| "not-an-int" ||])

main :: IO ()
main = print bad
