{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Main where

class MyC f where
  myC :: f a -> Int

newtype Bad a = Bad (a -> Int) deriving newtype MyC

main :: IO ()
main = pure ()
