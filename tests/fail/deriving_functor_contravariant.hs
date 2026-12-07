{-# LANGUAGE DeriveFunctor #-}

module Main where

data Bad a = Bad (a -> Int) deriving Functor

main :: IO ()
main = pure ()
