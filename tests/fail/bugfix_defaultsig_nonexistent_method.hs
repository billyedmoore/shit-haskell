{-# LANGUAGE DefaultSignatures #-}
module Main where
class Foo a where
  foo :: a -> String
  default bar :: Show a => a -> String
  bar = show
main :: IO ()
main = pure ()
