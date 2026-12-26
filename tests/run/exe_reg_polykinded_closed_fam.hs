{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
module Main where

import Data.Kind (Type)

data LoT k where
  LoT0  :: LoT Type
  (:&&:) :: t -> LoT k -> LoT (t -> k)
infixr 5 :&&:

type family HeadLoT (tys :: LoT (k -> k')) :: k where
  HeadLoT (a ':&&: _) = a

type family TailLoT (tys :: LoT (k -> k')) :: LoT k' where
  TailLoT (_ ':&&: as) = as

type family (f :: k) :@@: (tys :: LoT k) :: Type where
  f :@@: _  = f
  f :@@: as = f (HeadLoT as) :@@: TailLoT as

idApply :: forall f x xs. (f x :@@: xs) -> (f :@@: (x ':&&: xs))
idApply v = v

idApplyBack :: forall f x xs. (f :@@: (x ':&&: xs)) -> (f x :@@: xs)
idApplyBack v = v

main :: IO ()
main = do
  let x :: Either Int Bool
      x = idApplyBack @Either @Int @(Bool ':&&: 'LoT0) (idApply @Either @Int @(Bool ':&&: 'LoT0) (Right True))
  print x
