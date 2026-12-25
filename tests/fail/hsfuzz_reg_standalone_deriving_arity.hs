{-# LANGUAGE StandaloneDeriving #-}
module Main where

deriving instance Show Maybe

main :: IO ()
main = putStrLn "should not compile"
