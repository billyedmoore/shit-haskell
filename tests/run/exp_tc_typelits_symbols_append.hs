{-# LANGUAGE DataKinds, ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main where
import Data.Proxy (Proxy(..))
import GHC.TypeLits

main :: IO ()
main = do
  putStrLn (symbolVal (Proxy @(AppendSymbol "hello-" "world")))
  putStrLn (symbolVal (Proxy @(ConsSymbol 'X' "yz")))
  print (natVal (Proxy @(CharToNat 'A')))
  case someSymbolVal "dynamic" of
    SomeSymbol p -> putStrLn (symbolVal p)
