{-# LANGUAGE InstanceSigs, ScopedTypeVariables, TypeApplications #-}
module Main where

class Pairable a where
  pairWith :: b -> a -> (a, b)

instance Pairable Int where
  pairWith :: forall b. b -> Int -> (Int, b)
  pairWith y x =
    let f :: b -> (Int, b)
        f z = (x + 1, z)
    in f y

main :: IO ()
main = do
  print (pairWith @Int @String "hi" 41)
  print (pairWith True (9 :: Int))
