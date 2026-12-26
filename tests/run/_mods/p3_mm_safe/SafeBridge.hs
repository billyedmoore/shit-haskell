{-# LANGUAGE Trustworthy #-}
module SafeBridge (safeDouble) where

import UnsafeCore (rawDouble)

safeDouble :: Int -> Int
safeDouble = rawDouble
