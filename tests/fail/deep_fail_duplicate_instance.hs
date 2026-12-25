module Main where

class Foo a where
  foo :: a -> Int

instance Foo Int where
  foo x = x + 1

instance Foo Int where
  foo x = x + 2

main :: IO ()
main = print (foo (5 :: Int))
