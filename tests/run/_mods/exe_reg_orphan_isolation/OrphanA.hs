{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanA () where

import Base (Box (..), Tag (..))

instance Tag Box where
  tag (Box n) = n + 100
