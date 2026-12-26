{-# LANGUAGE DefaultSignatures #-}
module Main where
class Foo a where
  foo :: a -> String
  default foo :: Show a => a -> Int
  foo _ = 0
main :: IO ()
main = pure ()
