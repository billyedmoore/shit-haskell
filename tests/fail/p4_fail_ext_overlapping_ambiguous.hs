{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, OverlappingInstances #-}
module Main where
class C a b where c :: a -> b -> Int
instance C Int b where c _ _ = 1
instance C a Bool where c _ _ = 2
main :: IO ()
main = print (c (1 :: Int) True)
