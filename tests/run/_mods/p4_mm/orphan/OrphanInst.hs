{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanInst where

import ItemTy
import TagCls

instance Tag Item where
  tagOf (Item n) = "item:" ++ show n
