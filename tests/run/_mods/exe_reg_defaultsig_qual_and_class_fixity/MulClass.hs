{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
module MulClass
  ( Mul(..)
  , Combine(..)
  , Matrix(..)
  , Vec(..)
  ) where

newtype Matrix a = Matrix [[a]] deriving (Eq, Show)
newtype Vec a = Vec [a] deriving (Eq, Show)

instance Num a => Num (Matrix a) where
  Matrix xs + Matrix ys = Matrix (zipWith (zipWith (+)) xs ys)
  Matrix xs - Matrix ys = Matrix (zipWith (zipWith (-)) xs ys)
  Matrix xs * Matrix ys = Matrix (zipWith (zipWith (*)) xs ys)
  negate (Matrix xs) = Matrix (map (map negate) xs)
  abs (Matrix xs) = Matrix (map (map abs) xs)
  signum (Matrix xs) = Matrix (map (map signum) xs)
  fromInteger n = Matrix [[fromInteger n]]

-- Mirrors hmatrix's Internal.Container: fixity declared inside the class body.
class Mul a b c | a b -> c where
  infixl 7 <>
  (<>) :: Num t => a t -> b t -> c t

instance Mul Matrix Vec Vec where
  Matrix rows <> Vec v = Vec [sum (zipWith (*) row v) | row <- rows]

class Combine a where
  infixr 5 :+:
  type (:+:) a b
  combineOp :: a -> a

instance Combine Int where
  type Int :+: b = (Int, b)
  combineOp = (+ 1)
