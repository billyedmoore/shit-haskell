{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanB () where

import Base (Box (..), Tag (..))

instance Tag Box where
  tag (Box n) = n + 200
