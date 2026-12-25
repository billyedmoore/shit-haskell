{-# LANGUAGE AllowAmbiguousTypes, ConstraintKinds, DataKinds, GADTs, NoStarIsType,
             PolyKinds, ScopedTypeVariables, TypeApplications, TypeFamilies,
             TypeOperators #-}
module Main where

import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality ((:~:) (..))
import Data.Type.Ord (Compare, Max, Min, type (<=?))
import GHC.TypeLits

data Dict c where
  Dict :: c => Dict c

-- Mirrors constraints-0.14.4 Data.Constraint.Nat Min/Max definitions
type NatMin (m :: Nat) (n :: Nat) = If (m <=? n) m n
type NatMax (m :: Nat) (n :: Nat) = If (m <=? n) n m

-- Implicitly kinded `n` (matches Data.Constraint.Nat.minIsIdempotent / maxIsIdempotent)
minIsIdempotent :: Dict (NatMin n n ~ n)
minIsIdempotent = Dict

maxIsIdempotent :: Dict (NatMax n n ~ n)
maxIsIdempotent = Dict

-- Data.Type.Ord Min/Max directly
ordMinIdempotent :: forall (n :: Nat). Dict (Min n n ~ n)
ordMinIdempotent = Dict

ordMaxIdempotent :: forall (n :: Nat). Dict (Max n n ~ n)
ordMaxIdempotent = Dict

-- Reflexive CmpNat / CmpSymbol / CmpChar / Compare
cmpNatRefl :: forall (n :: Nat). CmpNat n n :~: 'EQ
cmpNatRefl = Refl

cmpSymRefl :: forall (s :: Symbol). CmpSymbol s s :~: 'EQ
cmpSymRefl = Refl

cmpCharRefl :: forall (c :: Char). CmpChar c c :~: 'EQ
cmpCharRefl = Refl

compareNatRefl :: forall (n :: Nat). Compare n n :~: 'EQ
compareNatRefl = Refl

compareSymRefl :: forall (s :: Symbol). Compare s s :~: 'EQ
compareSymRefl = Refl

compareCharRefl :: forall (c :: Char). Compare c c :~: 'EQ
compareCharRefl = Refl

compareAddRefl :: forall (n :: Nat). Compare (n + 1) (n + 1) :~: 'EQ
compareAddRefl = Refl

compareAddZeroRefl :: forall (n :: Nat). Compare (n + 0) n :~: 'EQ
compareAddZeroRefl = Refl

-- Built-in TypeNats / TypeLits algebraic identities
plusZeroR :: forall (n :: Nat). (n + 0) :~: n
plusZeroR = Refl

plusZeroL :: forall (n :: Nat). (0 + n) :~: n
plusZeroL = Refl

minusZeroR :: forall (n :: Nat). (n - 0) :~: n
minusZeroR = Refl

timesOneR :: forall (n :: Nat). (n * 1) :~: n
timesOneR = Refl

timesOneL :: forall (n :: Nat). (1 * n) :~: n
timesOneL = Refl

timesZeroR :: forall (n :: Nat). (n * 0) :~: 0
timesZeroR = Refl

timesZeroL :: forall (n :: Nat). (0 * n) :~: 0
timesZeroL = Refl

powZeroR :: forall (n :: Nat). (n ^ 0) :~: 1
powZeroR = Refl

powOneR :: forall (n :: Nat). (n ^ 1) :~: n
powOneR = Refl

powOneL :: forall (n :: Nat). (1 ^ n) :~: 1
powOneL = Refl

divOneR :: forall (n :: Nat). Div n 1 :~: n
divOneR = Refl

modOneR :: forall (n :: Nat). Mod n 1 :~: 0
modOneR = Refl

appendEmptyL :: forall (s :: Symbol). AppendSymbol "" s :~: s
appendEmptyL = Refl

appendEmptyR :: forall (s :: Symbol). AppendSymbol s "" :~: s
appendEmptyR = Refl

useMin :: forall n. KnownNat n => Proxy n -> Integer
useMin _ = case minIsIdempotent @n of
  Dict -> natVal (Proxy @(NatMin n n))

useMax :: forall n. KnownNat n => Proxy n -> Integer
useMax _ = case maxIsIdempotent @n of
  Dict -> natVal (Proxy @(NatMax n n))

main :: IO ()
main = do
  print (useMin (Proxy @7), useMax (Proxy @9))
  case (ordMinIdempotent @5, ordMaxIdempotent @5) of
    (Dict, Dict) -> print (natVal (Proxy @(Min 5 5)), natVal (Proxy @(Max 5 5)))
  case (cmpNatRefl @3, cmpSymRefl @"abc", cmpCharRefl @'z') of
    (Refl, Refl, Refl) -> putStrLn "cmp-ok"
  case (compareNatRefl @3, compareSymRefl @"abc", compareCharRefl @'z', compareAddRefl @3, compareAddZeroRefl @3) of
    (Refl, Refl, Refl, Refl, Refl) -> putStrLn "compare-ok"
  case (plusZeroR @4, plusZeroL @4, minusZeroR @4, timesOneR @4, timesOneL @4) of
    (Refl, Refl, Refl, Refl, Refl) -> putStrLn "alg1-ok"
  case (timesZeroR @4, timesZeroL @4, powZeroR @4, powOneR @4, powOneL @4, divOneR @4, modOneR @4) of
    (Refl, Refl, Refl, Refl, Refl, Refl, Refl) -> putStrLn "alg2-ok"
  case (appendEmptyL @"hi", appendEmptyR @"hi") of
    (Refl, Refl) -> putStrLn "sym-ok"
