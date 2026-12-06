{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
module Main where

import Data.Kind (Type)

type family Curry (xs :: [Type]) (r :: Type) :: Type where
  Curry '[]       r = r
  Curry (x ': xs) r = x -> Curry xs r

data IxEq i a b where
  IxEq :: (i -> a) ~ (i -> b) => IxEq i a b

class AppendIndices (xs :: [Type]) (ys :: [Type]) (ks :: [Type]) | xs ys -> ks where
  appendIndices :: IxEq i (Curry xs (Curry ys i)) (Curry ks i)

instance AppendIndices '[] ys ys where
  appendIndices = IxEq

instance AppendIndices xs ys ks => AppendIndices (x ': xs) ys (x ': ks) where
  appendIndices :: forall i. IxEq i (Curry (x ': xs) (Curry ys i)) (Curry (x ': ks) i)
  appendIndices | IxEq <- appendIndices @xs @ys @ks @i = IxEq

applyAppended :: IxEq Int (Int -> Bool -> Int) (Int -> Bool -> Int) -> Int
applyAppended IxEq = 77

main :: IO ()
main = print (applyAppended (appendIndices @'[Int] @'[Bool] @'[Int, Bool]))
