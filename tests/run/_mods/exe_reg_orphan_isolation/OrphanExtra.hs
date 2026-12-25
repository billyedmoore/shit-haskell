{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanExtra () where

import Base (Extra (..), Item (..))

instance Extra Item where
  extra (Item n) = n * 10
