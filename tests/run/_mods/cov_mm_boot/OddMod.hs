module OddMod where
import {-# SOURCE #-} EvenMod

data OddList a = OCons a (EvenList a)

sumOdd :: Num a => OddList a -> a
sumOdd (OCons x xs) = x + sumEven xs

oddCheck :: OddList a -> Bool
oddCheck (OCons _ xs) = isEvenLen xs
