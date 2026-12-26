{-# OPTIONS_GHC -Wno-orphans #-}
module SiblingOrphan where

import HiddenCls
import HiddenTy

instance HiddenTag HiddenItem where
  hiddenTag (HiddenItem n) = show n
