{-# LANGUAGE DerivingVia #-}
module Main where
import Data.Monoid (Sum(..))
newtype N = N Int deriving Semigroup via Sum
main :: IO ()
main = pure ()
