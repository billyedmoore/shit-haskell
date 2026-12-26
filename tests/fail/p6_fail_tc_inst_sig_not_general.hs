{-# LANGUAGE InstanceSigs #-}
module Main where
class C a where
  meth :: a -> b -> a
instance C Int where
  meth :: Int -> Int -> Int
  meth x _ = x
main :: IO ()
main = print (meth (1 :: Int) 'a')
