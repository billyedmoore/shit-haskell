{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

-- Missing extra-constraints wildcard `_ =>`: Show a must NOT be silently inferred.
badShow :: a -> _
badShow x = show x

main :: IO ()
main = putStrLn (badShow (1 :: Int))
