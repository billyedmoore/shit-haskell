{-# LANGUAGE Haskell2010, GeneralizedNewtypeDeriving #-}
module InferredUnsafeGnd (N (..)) where

newtype N = N Int deriving (Eq, Num)
