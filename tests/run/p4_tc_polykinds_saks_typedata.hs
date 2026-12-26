{-# LANGUAGE PolyKinds, StandaloneKindSignatures, TypeData, TypeFamilies, DataKinds #-}
module Main where

import Data.Kind (Type)

type data Phase = Parse | Check | Emit

type PhaseCode :: Phase -> Type
type family PhaseCode p where
  PhaseCode Parse = Int
  PhaseCode Check = Bool
  PhaseCode Emit  = String

type ProxyK :: forall k. k -> Type
data ProxyK a = ProxyK

describe :: ProxyK p -> PhaseCode p -> String
describe _ _ = "ok"

main :: IO ()
main = do
  putStrLn (describe (ProxyK :: ProxyK Parse) 1)
  putStrLn (describe (ProxyK :: ProxyK Check) True)
  putStrLn (describe (ProxyK :: ProxyK Emit) "done")
