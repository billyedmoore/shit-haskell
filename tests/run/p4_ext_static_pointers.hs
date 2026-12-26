{-# LANGUAGE StaticPointers #-}
module Main where
import GHC.StaticPtr

sp :: StaticPtr (Int -> Int)
sp = static (+ 1)

main :: IO ()
main = print (deRefStaticPtr sp 41)
