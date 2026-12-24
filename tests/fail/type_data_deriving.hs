{-# LANGUAGE TypeData #-}
module Main where

type data Foo = Bar deriving (Show)

main :: IO ()
main = pure ()
