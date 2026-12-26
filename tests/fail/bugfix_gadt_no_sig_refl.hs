{-# LANGUAGE GADTs #-}
module Main where
data EqT a b where
  Refl :: EqT a a
f Refl x = x
main :: IO ()
main = print (f Refl (1 :: Int))
