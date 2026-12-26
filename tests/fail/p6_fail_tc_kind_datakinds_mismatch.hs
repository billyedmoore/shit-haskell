{-# LANGUAGE DataKinds, KindSignatures #-}
module Main where
import GHC.TypeLits
data V (n :: Nat) = V
bad :: V 'True
bad = V
main :: IO ()
main = pure ()
