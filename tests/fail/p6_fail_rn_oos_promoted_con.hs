{-# LANGUAGE DataKinds, KindSignatures #-}
module Main where
import Data.Proxy
x :: Proxy 'NoSuchPromotedCon
x = Proxy
main :: IO ()
main = pure ()
