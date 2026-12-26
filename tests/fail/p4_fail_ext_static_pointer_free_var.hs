{-# LANGUAGE StaticPointers #-}
module Main where
import GHC.StaticPtr
f :: Int -> StaticPtr Int
f x = static x
main :: IO ()
main = pure ()
