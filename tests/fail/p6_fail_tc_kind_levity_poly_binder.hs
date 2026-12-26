{-# LANGUAGE PolyKinds, RankNTypes, DataKinds #-}
module Main where
import GHC.Exts
bad :: forall (r :: RuntimeRep) (a :: TYPE r). a -> a
bad x = x
main :: IO ()
main = pure ()
