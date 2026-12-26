{-# LANGUAGE TemplateHaskell #-}
module Main where

import P4THHelpers

$(mkHelperDec)

sumPair :: $(mkIntPairTy) -> Int
sumPair $(mkPairPat) = a + b

main :: IO ()
main = do
  print ($(mkConstExp 4) :: Int)
  print (sumPair (10, 25))
  print (generatedAdd 3 4)
