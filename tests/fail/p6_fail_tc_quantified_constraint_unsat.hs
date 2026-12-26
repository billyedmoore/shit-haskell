{-# LANGUAGE QuantifiedConstraints, RankNTypes #-}
module Main where
data NoEq a = NoEq a
check :: (forall a. Eq a => Eq (f a)) => f Int -> Bool
check x = x == x
main :: IO ()
main = print (check (NoEq 1))
