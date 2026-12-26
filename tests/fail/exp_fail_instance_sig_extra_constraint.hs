{-# LANGUAGE InstanceSigs #-}
module Main where
class C a where
  m :: a -> b -> String
instance C Int where
  m :: Show b => Int -> b -> String
  m _ y = show y
main :: IO ()
main = pure ()
