{-# LANGUAGE QuantifiedConstraints, UndecidableInstances #-}
module Main where

newtype Fix f = Fix (f (Fix f))

instance (forall a. Eq a => Eq (f a)) => Eq (Fix f) where
  Fix a == Fix b = a == b

instance (forall a. Show a => Show (f a)) => Show (Fix f) where
  showsPrec d (Fix x) = showParen (d > 10) (showString "Fix " . showsPrec 11 x)

data ExprF r = LitF Int | AddF r r deriving (Eq, Show)

main :: IO ()
main = do
  let e1 = Fix (AddF (Fix (LitF 2)) (Fix (LitF 3)))
      e2 = Fix (AddF (Fix (LitF 2)) (Fix (LitF 3)))
      e3 = Fix (LitF 5)
  print (e1 == e2, e1 == e3)
  print e1
