{-# LANGUAGE NoStaticPointers #-}
module Main where
import GHC.StaticPtr
sp :: StaticPtr Bool
sp = static True
main :: IO ()
main = print (deRefStaticPtr sp)
