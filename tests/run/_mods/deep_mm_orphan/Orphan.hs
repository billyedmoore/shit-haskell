{-# OPTIONS_GHC -Wno-orphans #-}
module Orphan () where

import Types (Metric (..), Score (..))

instance Score Metric where
  score (Metric n s) = n * 2 + length s
