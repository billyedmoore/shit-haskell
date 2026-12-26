module Main where
class C a where
  f1 :: a -> Int
  f2 :: a -> Int
  f1 = f2
  f2 = f1
  {-# MINIMAL f1 | f2 #-}
instance C Int
main :: IO ()
main = pure ()
