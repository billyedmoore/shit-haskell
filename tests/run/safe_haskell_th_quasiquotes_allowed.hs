{-# LANGUAGE Haskell2010, Safe, TemplateHaskell, QuasiQuotes #-}
module Main where

import TrustworthyQuoter

main :: IO ()
main = putStrLn [good|hello|]
