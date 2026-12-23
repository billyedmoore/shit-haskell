module Main where

data A = A
data B = B

class Cls a where
  op :: a -> a

both :: (A, B)
both = (op A, op B)

main :: IO ()
main = pure ()
