{-# LANGUAGE QuantifiedConstraints #-}
module Main where
data NoEq a = NoEq a
check :: (forall a. Eq a => Eq (f a)) => f Int -> f Int -> Bool
check x y = x == y
main :: IO ()
main = print (check (NoEq 1) (NoEq 2))
