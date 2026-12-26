module EvenMod where
import OddMod

data EvenList a = ENil | ECons a (OddList a)

isEvenLen :: EvenList a -> Bool
isEvenLen ENil = True
isEvenLen (ECons _ os) = oddCheck os

sumEven :: Num a => EvenList a -> a
sumEven ENil = 0
sumEven (ECons x os) = x + sumOdd os
