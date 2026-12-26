{-# LANGUAGE QuantifiedConstraints, FlexibleInstances, UndecidableInstances, StandaloneDeriving #-}
module Main where

-- Fixpoint with QuantifiedConstraints
newtype Fix f = In { out :: f (Fix f) }

instance (forall a. Show a => Show (f a)) => Show (Fix f) where
  showsPrec d (In x) = showParen (d > 10) (showString "In " . showsPrec 11 x)

instance (forall a. Eq a => Eq (f a)) => Eq (Fix f) where
  In x == In y = x == y

data ExprF r = ValF Int | AddF r r | NegF r deriving (Eq, Show, Functor)

-- Quantified constraint as superclass
class (forall a. Eq a => Eq (f a)) => Eq1' f where
  eq1' :: Eq a => f a -> f a -> Bool
  eq1' = (==)

instance Eq1' Maybe
instance Eq1' []

evalFix :: Fix ExprF -> Int
evalFix (In (ValF n)) = n
evalFix (In (AddF a b)) = evalFix a + evalFix b
evalFix (In (NegF a)) = negate (evalFix a)

main :: IO ()
main = do
  let e1 = In (AddF (In (ValF 10)) (In (NegF (In (ValF 3)))))
      e2 = In (AddF (In (ValF 10)) (In (NegF (In (ValF 3)))))
      e3 = In (ValF 7)
  print (evalFix e1, e1 == e2, e1 == e3)
  putStrLn (show e1)
  print (eq1' (Just (3 :: Int)) (Just 3), eq1' [1,2 :: Int] [1,3])
