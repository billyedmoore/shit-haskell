{-# LANGUAGE Haskell2010, Rank2Types #-}
module Main where

applyPair :: (forall a. a -> a) -> (Int, String) -> (Int, String)
applyPair f (n, s) = (f n, f s)

main :: IO ()
main = print (applyPair id (42, "ok"))
