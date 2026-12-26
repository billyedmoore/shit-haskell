{-# LANGUAGE DeriveGeneric, ExistentialQuantification #-}
module Main where
import GHC.Generics (Generic)
data Ex = forall a. Ex a deriving Generic
main :: IO ()
main = pure ()
