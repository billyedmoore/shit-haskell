{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for kind-generics `Generics.Kind.Examples`:
-- A non-data type family equation whose LHS mentions a data family application
-- (`type RepK (HappyFamily (Maybe a)) = ...`) must still match after the
-- argument has been normalized to the data instance representation (`R:...`).
module Main where

import Data.Kind (Type)

data LoT (k :: Type) :: Type where
  LoT0 :: LoT Type
  (:&&:) :: a -> LoT k -> LoT (a -> k)

type (:@@:) :: forall k. k -> LoT k -> Type
type family f :@@: x where
  (f :: Type) :@@: _ = f
  f :@@: (a ':&&: as) = f a :@@: as

data Atom d k where
  Kon :: t -> Atom d Type

type family Interpret (t :: Atom d Type) (x :: LoT d) :: Type where
  Interpret ('Kon t) _ = t

newtype Field (t :: Atom d Type) (x :: LoT d) where
  Field :: { unField :: Interpret t x } -> Field t x

class GenericK (f :: k) where
  type family RepK f :: LoT k -> Type
  fromK :: f :@@: x -> RepK f x
  toK :: RepK f x -> f :@@: x

data family HappyFamily t
data instance HappyFamily (Maybe a) = HFM Bool
data instance HappyFamily [a]       = HFL a

instance GenericK HappyFamily where
  type RepK HappyFamily = Field ('Kon Int)
  fromK = undefined
  toK = undefined

instance GenericK (HappyFamily (Maybe a)) where
  type RepK (HappyFamily (Maybe a)) = Field ('Kon Bool)
  fromK (HFM x) = Field x
  toK (Field x) = HFM x

instance GenericK (HappyFamily [a]) where
  type RepK (HappyFamily [a]) = Field ('Kon a)
  fromK (HFL x) = Field x
  toK (Field x) = HFL x

main :: IO ()
main = do
  let r1 :: Field ('Kon Bool) 'LoT0
      r1 = fromK (HFM True :: HappyFamily (Maybe Int))
      HFM b = toK r1 :: HappyFamily (Maybe Int)
      r2 :: Field ('Kon Int) 'LoT0
      r2 = fromK (HFL (42 :: Int) :: HappyFamily [Int])
      HFL n = toK r2 :: HappyFamily [Int]
  print (b, n)
