{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances,
             UndecidableInstances, ScopedTypeVariables #-}
module Main where

data Z = Z deriving Show
data S n = S n deriving Show

class AddN a b c | a b -> c where
  addN :: a -> b -> c

instance AddN Z b b where
  addN Z b = b

instance AddN a b c => AddN (S a) b (S c) where
  addN (S a) b = S (addN a b)

class ToInt n where
  toInt :: n -> Int

instance ToInt Z where toInt _ = 0
instance ToInt n => ToInt (S n) where toInt (S n) = 1 + toInt n

main :: IO ()
main = do
  let two   = S (S Z)
      three = S (S (S Z))
      five  = addN two three
      seven = addN two five
  print (toInt five, toInt seven)
