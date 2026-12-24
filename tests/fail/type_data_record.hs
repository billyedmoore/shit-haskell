{-# LANGUAGE TypeData #-}
module Main where

type data Foo = Bar { unBar :: Int }

main :: IO ()
main = pure ()
