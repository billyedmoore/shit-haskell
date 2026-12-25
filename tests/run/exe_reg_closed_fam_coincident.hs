{-# LANGUAGE AllowAmbiguousTypes, DataKinds, PolyKinds, ScopedTypeVariables, TypeApplications, TypeFamilies, TypeOperators #-}
module Main where

import Data.Proxy (Proxy(..))

type family Concat (xs :: [k]) (ys :: [k]) :: [k] where
  Concat '[] '[]      = '[]
  Concat '[] ys       = ys
  Concat (x ': xs) ys = x ': Concat xs ys

type family ApplyAll (e :: t) (xs :: [t -> k]) :: [k] where
  ApplyAll e '[]       = '[]
  ApplyAll e (f ': fs) = f e ': ApplyAll e fs

coincidentConcat :: Proxy (ApplyAll a (Concat '[] fs)) -> Proxy (Concat '[] (ApplyAll a fs))
coincidentConcat Proxy = Proxy

main :: IO ()
main = do
  let _ = coincidentConcat @Int @'[Maybe, []] Proxy
  putStrLn "coincident-overlap-ok"
