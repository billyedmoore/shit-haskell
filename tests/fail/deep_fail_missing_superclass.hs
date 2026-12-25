module Main where

data MyT = MyT Int

instance Ord MyT where
  compare (MyT a) (MyT b) = compare a b

main :: IO ()
main = print (compare (MyT 1) (MyT 2))
