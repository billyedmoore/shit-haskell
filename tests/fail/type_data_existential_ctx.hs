{-# LANGUAGE GADTs, TypeData #-}
module Main where

type data Foo where
  Bar :: Eq a => a -> Foo

main :: IO ()
main = pure ()
