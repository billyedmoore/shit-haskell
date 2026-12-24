{-# LANGUAGE Haskell2010, Safe, TemplateHaskell, QuasiQuotes #-}
module Main where

x :: Int
x = $(pure (error "unused"))

main :: IO ()
main = print x
