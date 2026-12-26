module Main where
class B a => A a where fa :: a -> Int
class A a => B a where fb :: a -> Int
main :: IO ()
main = pure ()
