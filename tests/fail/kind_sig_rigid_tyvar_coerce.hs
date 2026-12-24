{-# LANGUAGE AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds, ScopedTypeVariables #-}
module Main where

data Proxy (a :: k) = Proxy

bad :: forall a (x :: Proxy a). a -> Int -> a
bad _ n = n

main :: IO ()
main = print (bad @Bool @('Proxy :: Proxy Bool) True 42)
