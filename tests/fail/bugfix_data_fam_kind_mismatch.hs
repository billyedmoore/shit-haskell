{-# LANGUAGE DataKinds, KindSignatures, TypeFamilies #-}
module Main where
import GHC.TypeNats (Nat)
data family DF (n :: Nat)
data instance DF Int = BadDF
main :: IO ()
main = pure ()
