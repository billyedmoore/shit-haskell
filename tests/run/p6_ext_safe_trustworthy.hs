{-# LANGUAGE Safe #-}
module Main where
import TrustMod (pureSum)

main :: IO ()
main = print (pureSum [1..100])
