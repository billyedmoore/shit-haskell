{-# LANGUAGE AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds, ScopedTypeVariables #-}
module Main where

data Proxy (a :: k) = Proxy

bad2 :: forall k (x :: Proxy k). k -> k
bad2 _ = True

main :: IO ()
main = print (bad2 @Int @('Proxy :: Proxy Int) 42)
