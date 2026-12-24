{-# LANGUAGE AllowAmbiguousTypes, ConstraintKinds, FlexibleContexts, RankNTypes, ScopedTypeVariables, TypeApplications, TypeFamilies, TypeOperators #-}
module Main where

type family F1 a where
  F1 Int = Int
  F1 a = a

type family F2 a where
  F2 Int = Int
  F2 a = a

type family Gate x a b where
  Gate () a b = (a, b)

data Proxy a = Proxy

ignore :: forall c r. (c => r) -> r -> r
ignore _ y = y

mkGate :: Proxy x -> a -> b -> Gate x a b
mkGate _ _ _ = error "mkGate"

idF1 :: Proxy m -> F1 m -> F1 m
idF1 _ x = x

idF2 :: Proxy m -> F2 m -> F2 m
idF2 _ x = x

coerceStolen :: forall a. F1 a -> F2 a -> Bool
coerceStolen x1 x2 =
  let go = \px pm y1 y2 ->
        let g :: (F1 a, Bool)
            g = mkGate px (idF1 pm y1) (idF2 pm y2)
            step2 :: Proxy ()
            step2 = ignore @(F2 a ~ Bool) px (Proxy :: Proxy ())
        in seq step2 g
  in snd (go Proxy (Proxy :: Proxy a) x1 x2)

main :: IO ()
main = print (coerceStolen @Int 42 42)
