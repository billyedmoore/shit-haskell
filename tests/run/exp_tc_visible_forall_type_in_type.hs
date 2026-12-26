{-# LANGUAGE DataKinds, PolyKinds, ScopedTypeVariables, TypeApplications #-}
module Main where
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)

showKindRep :: forall k (a :: k). Typeable a => Proxy a -> String
showKindRep p = show (typeRep p)

data KPair (a :: k1) (b :: k2) = KPair

tagKPair :: forall k1 k2 (a :: k1) (b :: k2). (Typeable a, Typeable b) => KPair a b -> (String, String)
tagKPair _ = (show (typeRep (Proxy @a)), show (typeRep (Proxy @b)))

main :: IO ()
main = do
  putStrLn (showKindRep @Type @Int Proxy)
  putStrLn (showKindRep @(Type -> Type) @Maybe Proxy)
  print (tagKPair (KPair :: KPair Int Maybe))
  print (tagKPair (KPair :: KPair Either (Int, Bool)))
