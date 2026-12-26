{-# LANGUAGE Trustworthy #-}
module TrustworthyMid (trustedVal) where

import UnsafeInner (unsafeVal)

trustedVal :: Int
trustedVal = unsafeVal + 3
