{-# LANGUAGE DataKinds, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, TypeFamilies #-}
module Main where

data Dir = Client | Server
data Method (d :: Dir) = MC | MS
data Proxy (a :: k) = Proxy

appP :: forall k (x :: k) y. (Proxy x -> y) -> Proxy x -> y
appP f p = f p

indirectBad :: (forall (a :: Method 'Server). Proxy a -> Int) -> Int
indirectBad g = appP g (Proxy :: Proxy ('MC :: Method 'Client))

main :: IO ()
main = putStrLn "ok"
