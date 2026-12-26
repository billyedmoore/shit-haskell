{-# LANGUAGE Trustworthy #-}
module P5TrustworthyBridge (safeCompute) where

import P5UnsafeImpl (rawCompute)

safeCompute :: Int -> Int
safeCompute = rawCompute
