{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

f :: Int -> Int
f $$(undefined) = 0

main :: IO ()
main = print (f 1)
