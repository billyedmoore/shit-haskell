module Base (Item(..), baseVal) where

data Item = I1 Int | I2 String deriving (Eq, Show)

baseVal :: Int
baseVal = 10
