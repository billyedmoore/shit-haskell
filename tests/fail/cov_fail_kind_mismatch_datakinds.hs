{-# LANGUAGE DataKinds, KindSignatures #-}
module Main where
import GHC.TypeLits (Nat)
data ProxyBool (b :: Bool) = PB
bad :: ProxyBool 0
bad = PB
main :: IO ()
main = pure ()
