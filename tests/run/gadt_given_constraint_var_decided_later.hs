-- A GADT pattern's given whose class is decided by a later argument (vinyl's
-- `rmap (\(Compose (Dict x)) -> show x) $ reifyConstraint @Show xs`).
{-# LANGUAGE GADTs, ConstraintKinds, KindSignatures, PolyKinds, RankNTypes, TypeOperators, TypeApplications, ScopedTypeVariables, AllowAmbiguousTypes #-}
import Data.Kind
import Data.Functor.Const
data Dict c a where
  Dict :: c a => a -> Dict c a
newtype Compose (f :: l -> Type) (g :: k -> l) (x :: k) = Compose { getCompose :: f (g x) }
type f :. g = Compose f g

rmap :: (forall x. f x -> g x) -> [f Int] -> [g Int]
rmap h = map h

reify :: forall c f. c (f Int) => [f Int] -> [(Dict c :. f) Int]
reify = map (Compose . Dict)

f :: forall f. Show (f Int) => [f Int] -> [String]
f xs = map getConst . rmap (\(Compose (Dict x)) -> Const $ show x) $ reify @Show xs

main = print (f [Just (3::Int)])
