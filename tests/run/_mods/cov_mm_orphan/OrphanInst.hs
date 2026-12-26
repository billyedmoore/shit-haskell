{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanInst () where
import Cls
import Types
instance {-# OVERLAPPING #-} Describe (Wrap Int) where
  describe (Wrap n) = "special-int:" ++ show (n * 2)
