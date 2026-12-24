{-# LANGUAGE AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds, ScopedTypeVariables #-}
module Main where

data Proxy (a :: k) = Proxy

bad :: forall k (x :: Proxy k). k -> Int -> k
bad _ n = n

main :: IO ()
main = print (bad @Bool @('Proxy :: Proxy Bool) True 42)
