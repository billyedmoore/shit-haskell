{-# LANGUAGE TypeData #-}
module Main where

type data Foo = Bar !Int

main :: IO ()
main = pure ()
