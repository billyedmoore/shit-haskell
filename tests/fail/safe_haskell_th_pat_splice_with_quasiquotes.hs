{-# LANGUAGE Haskell2010, Safe, TemplateHaskell, QuasiQuotes #-}
module Main where

f :: Int -> Int
f $(pure (error "unused")) = 1

main :: IO ()
main = print (f 1)
