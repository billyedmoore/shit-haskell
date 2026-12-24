{-# LANGUAGE Safe #-}
{-# LANGUAGE DerivingVia #-}
module Main where

newtype N = N Int deriving (Eq, Show) via Int

main :: IO ()
main = print (N 1)
