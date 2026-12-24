{-# LANGUAGE Haskell2010, Trustworthy, FlexibleInstances #-}
module OverlapTrustworthy where

import OverlapBase

instance {-# OVERLAPPING #-} Tag [Int] where
  tag _ = 2
