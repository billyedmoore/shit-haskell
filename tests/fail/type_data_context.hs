{-# LANGUAGE DatatypeContexts, TypeData #-}
module Main where

type data Eq a => Foo a = Bar a

main :: IO ()
main = pure ()
