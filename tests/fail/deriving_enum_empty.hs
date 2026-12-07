{-# LANGUAGE EmptyDataDeriving #-}

module Main where

data Empty deriving Enum

main :: IO ()
main = pure ()
