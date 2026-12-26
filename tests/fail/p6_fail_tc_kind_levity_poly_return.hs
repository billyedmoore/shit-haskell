{-# LANGUAGE PolyKinds, RankNTypes, DataKinds #-}
module Main where
import GHC.Exts
bad :: forall (r :: RuntimeRep) (a :: TYPE r). (Int -> a) -> a
bad f = let x = f 1 in x
main :: IO ()
main = pure ()
