{-# LANGUAGE DefaultSignatures, DeriveAnyClass #-}
module Main where

-- Diamond superclass hierarchy + default methods + DefaultSignatures + DeriveAnyClass.
class Base a where
  baseId :: a -> Int

class Base a => LeftC a where
  leftVal :: a -> Int
  leftVal x = baseId x + 10

class Base a => RightC a where
  rightVal :: a -> Int
  rightVal x = baseId x * 2

class (LeftC a, RightC a) => Diamond a where
  combine :: a -> Int
  default combine :: Show a => a -> Int
  combine x = leftVal x + rightVal x + length (show x)

data Item = Item Int
  deriving (Show, LeftC, RightC, Diamond)

instance Base Item where
  baseId (Item n) = n

data Custom = Custom Int
  deriving (Show)

instance Base Custom where
  baseId (Custom n) = n

instance LeftC Custom where
  leftVal (Custom n) = n + 100

instance RightC Custom

instance Diamond Custom where
  combine x = leftVal x - rightVal x

main :: IO ()
main = do
  print (combine (Item 7))
  print (combine (Custom 7))
