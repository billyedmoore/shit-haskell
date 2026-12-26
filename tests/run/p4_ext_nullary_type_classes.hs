{-# LANGUAGE Haskell2010, NullaryTypeClasses #-}
module Main where

class Answer where
  answer :: Int

instance Answer where
  answer = 42

main :: IO ()
main = print answer
