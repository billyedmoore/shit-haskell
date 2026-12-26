{-# LANGUAGE PolyKinds, DataKinds, RankNTypes, KindSignatures #-}
module Main where

import GHC.Exts (TYPE, RuntimeRep)

bad :: forall (r :: RuntimeRep) (a :: TYPE r). a -> Int
bad x = 1

main :: IO ()
main = print (bad (5 :: Int))
