{-# LANGUAGE DerivingVia #-}
module Main where
import Data.Functor.Identity (Identity(..))
newtype BadVia = BadVia Int deriving Show via (Identity String)
main :: IO ()
main = pure ()
