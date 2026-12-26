{-# OPTIONS_GHC -Wno-orphans #-}
module OrphInst () where
import OrphDef
instance Score Tag where score (Tag n) = n * 10
