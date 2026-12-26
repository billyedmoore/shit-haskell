{-# LANGUAGE Haskell2010 #-}
module Main where
type MyInt = Int
class C a where f :: a -> Int
instance C MyInt where f x = x
main :: IO ()
main = print (f (1 :: Int))
