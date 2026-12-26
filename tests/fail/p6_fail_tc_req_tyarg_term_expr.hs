{-# LANGUAGE RequiredTypeArguments, ExplicitNamespaces #-}
module Main where
import Data.Proxy
mkP :: forall a -> Proxy a
mkP (type t) = Proxy @t
bad = mkP (1 + 2)
main :: IO ()
main = pure ()
