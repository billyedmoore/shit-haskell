{-# LANGUAGE AllowAmbiguousTypes, DeriveGeneric, FlexibleContexts, KindSignatures,
             PolyKinds, ScopedTypeVariables, TypeApplications, TypeFamilies,
             TypeOperators #-}
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Kind (Type)
import GHC.Generics (Generic (..))

newtype Id a = Id a deriving (Eq, Show)
newtype Age = Age Int deriving (Eq, Show)
newtype Wrap1 f a = Wrap1 (f a) deriving (Eq, Show)
newtype Wrap2 p a b = Wrap2 (p a b) deriving (Eq, Show)

-- generic-data-1.1.0.2 Generic.Data.Internal.Utils.coerce1
coerce1 :: Coercible f g => f x -> g x
coerce1 = coerce

-- Multi-arg curried higher-kinded application congruence
coerce2 :: Coercible f g => f x y -> g x y
coerce2 = coerce

-- Unequal application spine lengths (peeling one App at a time)
coercePartial :: Coercible (f a) g => f a b -> g b
coercePartial = coerce

-- Nominal equality on argument combined with higher-kinded Coercible head
coerceNomArg :: (Coercible f g, a ~ b) => f a -> g b
coerceNomArg = coerce

-- generic-lens-core-2.3.0.0 Data.Generics.Product.Internal.Positions.coerced pattern
coercePair :: (Coercible s s', Coercible t t') => (s x -> s' x, t' x -> t x)
coercePair = (coerce, coerce)

-- Transitivity across higher-kinded Coercible givens
coerceTrans :: forall (f :: Type -> Type) (g :: Type -> Type) (h :: Type -> Type) x. (Coercible f g, Coercible g h) => f x -> h x
coerceTrans = coerce

-- Head-spine prefix rewriting into a newtype / representational constructor
coerceToId :: Coercible f Id => f Int -> Int
coerceToId = coerce

coerceFromId :: Coercible f Id => Int -> f Int
coerceFromId = coerce

coerceToMaybe :: Coercible f Maybe => f Age -> Maybe Int
coerceToMaybe = coerce

-- Saturated higher-kinded type family head (GHC.Generics.Rep)
coerceRep :: forall a b x. Coercible (Rep a) (Rep b) => Rep a x -> Rep b x
coerceRep = coerce

data A = A Int deriving (Eq, Show, Generic)

newtype FlipMaybe a = FlipMaybe (Maybe a) deriving (Eq, Show)
newtype Id2 a = Id2 (Id a) deriving (Eq, Show)

main :: IO ()
main = do
  let x1 :: Wrap1 Maybe Int
      x1 = coerce1 (Just (42 :: Int))
  let x2 :: Wrap2 Either Int String
      x2 = coerce2 (Right "ok" :: Either Int String)
  let x3 :: Wrap1 (Either Int) String
      x3 = coercePartial (Right "part" :: Either Int String)
  let x4 :: Wrap1 Maybe Int
      x4 = coerceNomArg (Just (7 :: Int))
  let (toW, fromW) = coercePair :: (Maybe Int -> Wrap1 Maybe Int, Wrap1 Maybe Int -> Maybe Int)
  let x5 = fromW (toW (Just 99))
  let x6 :: Wrap1 FlipMaybe Int
      x6 = coerceTrans @Maybe @FlipMaybe (Just (11 :: Int))
  let x7 :: Int
      x7 = coerceToId (Id2 (Id 55))
  let x8 :: Id2 Int
      x8 = coerceFromId 56
  let x9 :: Maybe Int
      x9 = coerceToMaybe (FlipMaybe (Just (Age 12)))
  let repA = from (A 7)
      repA' = coerceRep @A @A repA
      a' = to repA' :: A
  print x1
  print x2
  print x3
  print x4
  print x5
  print x6
  print (x7, x8, x9, a')
