{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module RightOrphan () where
import BaseDef
import LeftReexp (Wrapped(..))

instance Tag Wrapped where
  tagOf (Wrapped n) = "Wrapped:" ++ show n

type instance F Wrapped = Int
