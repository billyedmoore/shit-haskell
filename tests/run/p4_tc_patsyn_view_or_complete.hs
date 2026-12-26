{-# LANGUAGE PatternSynonyms, ViewPatterns, OrPatterns #-}
module Main where

data Sign = Neg | Zero | Pos deriving Show

classify :: Int -> Sign
classify n | n < 0     = Neg
           | n == 0    = Zero
           | otherwise = Pos

pattern IsNeg :: Int
pattern IsNeg <- (classify -> Neg)

pattern IsZero :: Int
pattern IsZero <- (classify -> Zero) where
  IsZero = 0

pattern IsPos :: Int
pattern IsPos <- (classify -> Pos)

{-# COMPLETE IsNeg, IsZero, IsPos #-}

describe :: Int -> String
describe IsNeg  = "neg"
describe IsZero = "zero"
describe IsPos  = "pos"

isNonZero :: Sign -> Bool
isNonZero (Neg; Pos) = True
isNonZero Zero       = False

main :: IO ()
main = do
  print (map describe [-3, IsZero, 5])
  print (map isNonZero [Neg, Zero, Pos])
