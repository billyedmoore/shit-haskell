{-# LANGUAGE DerivingVia #-}
module Main where
import Data.Monoid (Sum(..))
data BadDataVia = BadDataVia Int deriving Eq via (Sum Int)
main :: IO ()
main = pure ()
