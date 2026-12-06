{-# LANGUAGE TypeFamilies #-}
module FamInst (F.Vec(BoolVec)) where

import qualified FamDef as F

data instance F.Vec Bool = BoolVec Int
