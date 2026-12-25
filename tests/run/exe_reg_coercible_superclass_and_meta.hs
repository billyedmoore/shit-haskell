{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy (..))

--------------------------------------------------------------------------------
-- Bug 1: Given Coercible via Superclass (sop-core Data.SOP.NP._safe_coerce_NP)
--------------------------------------------------------------------------------

newtype I a = I a deriving (Eq, Show)
newtype Age = Age Int deriving (Eq, Show)
newtype Name = Name String deriving (Eq, Show)

data NP :: (k -> Type) -> [k] -> Type where
  Nil  :: NP f '[]
  (:*) :: f x -> NP f xs -> NP f (x ': xs)

infixr 5 :*

data Shape :: [k1] -> [k2] -> Type where
  SNil  :: Shape '[] '[]
  SCons :: Shape xs ys -> Shape (x ': xs) (y ': ys)

type family AllZipF (c :: k1 -> k2 -> Constraint) (xs :: [k1]) (ys :: [k2]) :: Constraint where
  AllZipF _c '[]       '[]       = ()
  AllZipF  c (x ': xs) (y ': ys) = (c x y, AllZip c xs ys)

class AllZipF c xs ys => AllZip c xs ys where
  zipShape :: proxy c -> Shape xs ys

instance AllZip c '[] '[] where
  zipShape _ = SNil

instance (c x y, AllZip c xs ys) => AllZip c (x ': xs) (y ': ys) where
  zipShape p = SCons (zipShape p)

class Coercible (f x) (g y) => LiftedCoercible f g x y
instance Coercible (f x) (g y) => LiftedCoercible f g x y

class LiftedCoercible f g x y => SubLiftedCoercible f g x y
instance LiftedCoercible f g x y => SubLiftedCoercible f g x y

trans_NP
  :: forall c xs ys f g proxy.
     AllZip c xs ys
  => proxy c
  -> (forall x y. c x y => f x -> g y)
  -> NP f xs
  -> NP g ys
trans_NP p t = go (zipShape p)
  where
    go :: AllZip c xs' ys' => Shape xs' ys' -> NP f xs' -> NP g ys'
    go SNil      Nil       = Nil
    go (SCons s) (x :* xs) = t x :* go s xs

trans_NP_sym
  :: forall c xs ys f g proxy.
     AllZip c xs ys
  => proxy c
  -> (forall x y. c x y => g y -> f x)
  -> NP g ys
  -> NP f xs
trans_NP_sym p t = go (zipShape p)
  where
    go :: AllZip c xs' ys' => Shape xs' ys' -> NP g ys' -> NP f xs'
    go SNil      Nil       = Nil
    go (SCons s) (y :* ys) = t y :* go s ys

trans_NP_lifted
  :: forall c xs ys f g proxy.
     AllZip c xs ys
  => proxy c
  -> (forall x y. c x y => Maybe (f x) -> Maybe (g y))
  -> NP f xs
  -> NP g ys
trans_NP_lifted p t = go (zipShape p)
  where
    go :: AllZip c xs' ys' => Shape xs' ys' -> NP f xs' -> NP g ys'
    go SNil      Nil       = Nil
    go (SCons s) (x :* xs) =
      case t (Just x) of
        Just y  -> y :* go s xs
        Nothing -> error "impossible"

trans_NP_rev_args
  :: forall c xs ys f g proxy.
     AllZip c xs ys
  => (forall x y. c x y => f x -> g y)
  -> proxy c
  -> NP f xs
  -> NP g ys
trans_NP_rev_args t p = trans_NP p t

safeCoerceNP
  :: forall f g xs ys.
     AllZip (LiftedCoercible f g) xs ys
  => NP f xs -> NP g ys
safeCoerceNP = trans_NP (Proxy :: Proxy (LiftedCoercible f g)) coerce

safeCoerceNPSym
  :: forall f g xs ys.
     AllZip (LiftedCoercible f g) xs ys
  => NP g ys -> NP f xs
safeCoerceNPSym = trans_NP_sym (Proxy :: Proxy (LiftedCoercible f g)) coerce

safeCoerceNPLifted
  :: forall f g xs ys.
     AllZip (LiftedCoercible f g) xs ys
  => NP f xs -> NP g ys
safeCoerceNPLifted = trans_NP_lifted (Proxy :: Proxy (LiftedCoercible f g)) coerce

safeCoerceNPSub
  :: forall f g xs ys.
     AllZip (SubLiftedCoercible f g) xs ys
  => NP f xs -> NP g ys
safeCoerceNPSub = trans_NP (Proxy :: Proxy (SubLiftedCoercible f g)) coerce

safeCoerceNPRevArgs
  :: forall f g xs ys.
     AllZip (LiftedCoercible f g) xs ys
  => NP f xs -> NP g ys
safeCoerceNPRevArgs = trans_NP_rev_args coerce (Proxy :: Proxy (LiftedCoercible f g))

--------------------------------------------------------------------------------
-- Bug 2: Nominal-first Metavar Resolution in Coercible (pqueue MaxPQueue)
--------------------------------------------------------------------------------

newtype Down a = Down a deriving (Eq, Show)

instance Ord a => Ord (Down a) where
  compare (Down x) (Down y) = compare y x

data BinomTree rk k a = BinomTree !k a (rk k a)
data Zero k a = Zero
data Succ rk k a = Succ (BinomTree rk k a) (rk k a)
data BinomHeap rk k a = BHNil | BHCons (BinomTree rk k a) (BinomHeap (Succ rk) k a)

-- Nominal in k (inferred via `rk k a` in BinomTree)
data MinPQueue k a = Empty | MinPQ !Int !k a !(BinomHeap Zero k a)

newtype MaxPQueue k a = MaxPQ (MinPQueue (Down k) a)

minInsert :: Ord k => k -> a -> MinPQueue k a -> MinPQueue k a
minInsert k v Empty = MinPQ 1 k v BHNil
minInsert k v (MinPQ n k0 v0 h)
  | k <= k0   = MinPQ (n + 1) k v (BHCons (BinomTree k0 v0 Zero) BHNil)
  | otherwise = MinPQ (n + 1) k0 v0 h

q_mapMaybeWithKey :: Ord k => (k -> a -> Maybe b) -> MinPQueue k a -> MinPQueue k b
q_mapMaybeWithKey _ Empty = Empty
q_mapMaybeWithKey f (MinPQ _ k v h) =
  let base = case f k v of
        Just v' -> MinPQ 1 k v' BHNil
        Nothing -> Empty
  in case h of
       BHNil -> base
       BHCons (BinomTree k2 v2 Zero) _ ->
         case f k2 v2 of
           Just v2' -> minInsert k2 v2' base
           Nothing  -> base

mapMaybeWithKey :: Ord k => (k -> a -> Maybe b) -> MaxPQueue k a -> MaxPQueue k b
mapMaybeWithKey = coerce q_mapMaybeWithKey

mapMaybeWithKeyInt :: (Int -> a -> Maybe b) -> MaxPQueue Int a -> MaxPQueue Int b
mapMaybeWithKeyInt = coerce q_mapMaybeWithKey

maxInsert :: Ord k => k -> a -> MaxPQueue k a -> MaxPQueue k a
maxInsert = coerce minInsert

maxTop :: MaxPQueue k a -> Maybe (k, a)
maxTop (MaxPQ Empty)                  = Nothing
maxTop (MaxPQ (MinPQ _ (Down k) v _)) = Just (k, v)

main :: IO ()
main = do
  let np1 :: NP I '[Age, Name]
      np1 = I (Age 42) :* I (Name "alice") :* Nil
      np2 :: NP I '[Int, String]
      np2 = safeCoerceNP np1
      np3 :: NP I '[Age, Name]
      np3 = safeCoerceNPSym np2
      np4 :: NP I '[Int, String]
      np4 = safeCoerceNPLifted np1
      np5 :: NP I '[Int, String]
      np5 = safeCoerceNPSub np1
      np6 :: NP I '[Int, String]
      np6 = safeCoerceNPRevArgs np1
  case (np2, np3, np4, np5, np6) of
    ( I a2 :* I b2 :* Nil
      , I a3 :* I b3 :* Nil
      , I a4 :* I b4 :* Nil
      , I a5 :* I b5 :* Nil
      , I a6 :* I b6 :* Nil
      ) -> do
      print (a2, b2)
      print (a3, b3)
      print (a4, b4)
      print (a5, b5)
      print (a6, b6)

  let q0 :: MaxPQueue Int String
      q0 = maxInsert 10 "ten" (maxInsert 5 "five" (MaxPQ Empty))
      q1 = mapMaybeWithKey (\k v -> Just (v ++ ":" ++ show k)) q0
      q2 = mapMaybeWithKeyInt (\k v -> if k > 7 then Just (v ++ "!") else Nothing) q0
  -- Because MaxPQueue uses Down Int, key 10 is at the top (10 > 5 => Down 10 < Down 5).
  print (maxTop q1)
  print (maxTop q2)
