-- A wanted's superclass equality to a stuck family application fixes an unknown
-- (vinyl's `class (i ~ RIndex r rs) => RecElem ... i`, `rget = rgetC`).
{-# LANGUAGE DataKinds, TypeFamilies, FunctionalDependencies, UndecidableInstances, AllowAmbiguousTypes, PolyKinds, TypeOperators, ScopedTypeVariables, FlexibleInstances, UndecidableSuperClasses #-}
import Data.Kind

data N = Z | S N

type family Ix (r :: k) (rs :: [k]) :: N where
  Ix r (r ': rs) = 'Z
  Ix r (s ': rs) = 'S (Ix r rs)

data HL (rs :: [Type]) where
  HN :: HL '[]
  HC :: r -> HL rs -> HL (r ': rs)

class (i ~ Ix r rs) => Elem r r' rs rs' (i :: N) | r r' rs i -> rs' where
  getC :: r ~ r' => HL rs -> r

instance Elem r r' (r ': rs) (r' ': rs) 'Z where
  getC (HC x _) = x

instance (Ix r (s ': rs) ~ 'S i, Elem r r' rs rs' i) => Elem r r' (s ': rs) (s ': rs') ('S i) where
  getC (HC _ xs) = getC xs

get :: forall r rs. Elem r r rs rs (Ix r rs) => HL rs -> r
get = getC

main = do
  print (get (HC 'x' (HC True HN)) :: Bool)
  print (get (HC 'x' (HC True HN)) :: Char)
