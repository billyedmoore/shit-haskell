{-# LANGUAGE NoGeneralizedNewtypeDeriving #-}

module Main where

newtype N = N Int deriving Num

main :: IO ()
main = pure ()
