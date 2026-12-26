{-# LANGUAGE DataKinds, GADTs, NoStarIsType, ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main where
import Data.Proxy (Proxy(..))
import Data.Type.Ord (OrderingI(..))
import GHC.TypeNats

addNat :: forall a b. KnownNat (a + b) => Proxy a -> Proxy b -> Natural
addNat _ _ = natVal (Proxy :: Proxy (a + b))

mulPow :: forall a b. (KnownNat (a * b), KnownNat (a ^ b)) => Proxy a -> Proxy b -> (Natural, Natural)
mulPow _ _ = (natVal (Proxy :: Proxy (a * b)), natVal (Proxy :: Proxy (a ^ b)))

cmpTag :: forall a b. (KnownNat a, KnownNat b) => Proxy a -> Proxy b -> String
cmpTag pa pb = case cmpNat pa pb of
  LTI -> "LT"
  EQI -> "EQ"
  GTI -> "GT"

main :: IO ()
main = do
  print (addNat (Proxy @3) (Proxy @4))
  print (mulPow (Proxy @2) (Proxy @5))
  print (natVal (Proxy @(Div 17 5)), natVal (Proxy @(Mod 17 5)), natVal (Proxy @(Log2 16)))
  putStrLn (cmpTag (Proxy @2) (Proxy @5))
  putStrLn (cmpTag (Proxy @5) (Proxy @5))
  putStrLn (cmpTag (Proxy @9) (Proxy @5))
  case someNatVal 123 of
    SomeNat p -> print (natVal p)
