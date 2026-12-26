{-# LANGUAGE DataKinds, TypeFamilies #-}
module Main where
import Data.Proxy (Proxy(..))
type family Same a b :: Bool where
  Same a a = 'True
  Same a b = 'False
bad :: Proxy (Same Int Bool) -> Proxy 'True
bad p = p
main :: IO ()
main = pure ()
