{-# LANGUAGE TemplateHaskell #-}
module Main where

bad :: Int
bad = $$( [|| "wrong-type" ||] )

main :: IO ()
main = print bad
