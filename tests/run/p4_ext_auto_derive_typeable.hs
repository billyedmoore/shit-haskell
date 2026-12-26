{-# LANGUAGE AutoDeriveTypeable #-}
module Main where
import Data.Typeable

data Custom a = Custom a

main :: IO ()
main = print (typeOf (Custom (1 :: Int)) == typeOf (Custom (2 :: Int)))
