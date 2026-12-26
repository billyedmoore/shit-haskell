{-# LANGUAGE NamedWildCards, PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

-- Shared named wildcard `_a` must unify both positions to the same type.
badShared :: _a -> _a -> (Int, Bool)
badShared x y = (x + (1 :: Int), not y)

main :: IO ()
main = print (badShared 1 True)
