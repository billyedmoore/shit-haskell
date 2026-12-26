{-# LANGUAGE Haskell2010 #-}
module Main where
class C a where f :: a -> Int
instance C a where f _ = 1
main :: IO ()
main = print (f (1 :: Int))
