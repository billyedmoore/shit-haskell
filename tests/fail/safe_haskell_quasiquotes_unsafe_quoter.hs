{-# LANGUAGE Haskell2010, Safe, QuasiQuotes #-}
module Main where

import UnsafeQuoter

main :: IO ()
main = putStrLn [bad|hello|]
