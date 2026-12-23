module Main where

data A = A
data B = B

class Sup a where
  supOp :: a -> a

class Sup a => Sub a where
  m1 :: a -> Int
  m2 :: a -> Bool

instance Sub A where
  m1 _ = True
  m2 _ = 1 :: Int

instance Sub B where
  m1 _ = "bad"
  m2 _ = True

main :: IO ()
main = pure ()
