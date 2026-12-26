{-# LANGUAGE LinearTypes, GADTs #-}
module Main where

data Ur a where
  Ur :: a -> Ur a

lmap :: (a %m -> b) -> [a] %m -> [b]
lmap _ []     = []
lmap f (x:xs) = f x : lmap f xs

dupUr :: Ur a %1 -> (a, a)
dupUr (Ur x) = (x, x)

swapLin :: (a, b) %1 -> (b, a)
swapLin (x, y) = (y, x)

main :: IO ()
main = do
  print (lmap (+ (1 :: Int)) [1, 2, 3, 4])
  print (dupUr (Ur (42 :: Int)))
  print (swapLin (10 :: Int, "lin"))
