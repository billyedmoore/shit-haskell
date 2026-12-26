{-# LANGUAGE PartialTypeSignatures, NamedWildCards #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

addSame :: _ => _a -> _a -> _a
addSame x y = x + y

dupList :: _a -> [_]
dupList x = [x, x]

main :: IO ()
main = do
  print (addSame (10 :: Int) 32)
  print (dupList True)
