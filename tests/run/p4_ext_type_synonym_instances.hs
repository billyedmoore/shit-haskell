{-# LANGUAGE Haskell2010, TypeSynonymInstances, FlexibleInstances #-}
module Main where

type MyStr = [Char]

class Describe a where
  desc :: a -> String

instance Describe MyStr where
  desc s = "str:" ++ s

main :: IO ()
main = putStrLn (desc ("hello" :: MyStr))
