{-# LANGUAGE DataKinds, TypeOperators, TypeApplications, ScopedTypeVariables, ExplicitNamespaces, NoStarIsType #-}
module Main where
import Data.Proxy
import Data.Type.Equality
import GHC.TypeLits (AppendSymbol, SomeSymbol(..), charVal, sameSymbol, someSymbolVal, symbolVal)
import GHC.TypeNats (type (+), type (*), type (^), Div, Log2, Mod, SomeNat(..), natVal, sameNat, someNatVal)

main :: IO ()
main = do
  print (natVal (Proxy @(3 + 4 * 5)))
  print (natVal (Proxy @(2 ^ 10)))
  print (natVal (Proxy @(Div 17 5)), natVal (Proxy @(Mod 17 5)), natVal (Proxy @(Log2 1024)))
  putStrLn (symbolVal (Proxy @(AppendSymbol "hello-" "world")))
  print (charVal (Proxy @'Z'))
  case (someNatVal 42, someNatVal 42, someNatVal 99) of
    (SomeNat p1, SomeNat p2, SomeNat p3) -> do
      print (case sameNat p1 p2 of Just Refl -> True; Nothing -> False)
      print (case sameNat p1 p3 of Just Refl -> True; Nothing -> False)
      print (natVal p1, natVal p3)
  case (someSymbolVal "abc", someSymbolVal "abc", someSymbolVal "xyz") of
    (SomeSymbol s1, SomeSymbol s2, SomeSymbol s3) -> do
      print (case sameSymbol s1 s2 of Just Refl -> True; Nothing -> False)
      print (case sameSymbol s1 s3 of Just Refl -> True; Nothing -> False)
